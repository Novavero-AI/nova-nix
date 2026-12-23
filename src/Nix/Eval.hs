{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TupleSections #-}

-- | Nix expression evaluator.
--
-- Nix evaluation is LAZY.  Attribute set members and list elements
-- are stored as thunks and only forced when their value is demanded.
-- Function arguments are likewise thunked - @(x: 1) (throw "boom")@
-- returns @1@ because @x@ is never referenced.
--
-- The evaluator maintains an environment, a t'Env', that maps variable
-- names to thunks.  @let@, @with@, function application, and
-- recursive attribute sets all extend the environment.
--
-- Thunks, environments and values live in the C data layer, so
-- everything here that builds or forces one runs in an evaluation
-- session ('Nix.Eval.IO.withEvalSession').  The exceptions are the shared
-- @null@, @true@ and @false@ cells and each builtin's own cell, which are
-- C statics outside every arena.  Outside a session the first C call that
-- needs an arena raises 'Nix.Eval.CStatus.ArenaNotInitialized' instead of
-- faulting.
module Nix.Eval
  ( -- * Values (re-exported from Types)
    NixValue (..),
    BuiltinArg (..),
    Thunk (..),

    -- * Attribute sets (re-exported from Types)
    AttrSet (..),
    CAttrSet,
    attrSetFromMap,
    attrSetLookup,
    attrSetKeys,
    attrSetToMap,
    attrSetToAscList,
    attrSetMember,
    attrSetElems,
    attrSetNull,
    attrSetRemoveKeys,
    attrSetSize,

    -- * String context (re-exported from Types)
    StringContextElement (..),
    StringContext (..),
    emptyContext,
    mkStr,

    -- * Environment (re-exported from Types)
    Env (..),
    emptyEnv,

    -- * Evaluation monad (re-exported from Types)
    MonadEval (..),
    EvalPolicy (..),
    PathExistence (..),
    unrestrictedPolicy,
    PureEval,
    runPureEval,

    -- * Evaluation
    eval,
    sessionNames,
    evalParsed,
    compileSource,
    evalBytecode,
    force,
    deepForce,
    importedDerivationValue,

    -- * Writing a result
    resultAsString,
    resultAsJson,
    resultAsXml,
    XmlOutput (..),

    -- * Helpers (for Builtins)
    typeName,
    evaluated,
    readThunkValue,
    deferApply,

    -- * Failing with a refusal
    throwRefusal,

    -- * Fetcher transport validation (pure, exported for tests)
    checkGitUrl,
    checkGitRef,
    checkGitRev,

    -- * What a fetch hands its tool (exported for tests)
    gitUrlAttribute,
    gitRemote,
    GitRemote (..),
    gitRemoteText,
    gitFetchUrl,
    lsRemoteHead,

    -- * Remembered fetches (pure, exported for tests)
    FetchCache (..),
    fetchCacheKey,
    encodeFetchCache,
    decodeFetchCache,

    -- * Builtin definitions
    listedBuiltins,

    -- * Search path
    findInSearchPath,
    parseFlakeEntry,

    -- * Derivations
    inputModuloHashes,
    derivationAt,
    derivationRead,
    closureDerivations,

    -- * Reading a derivation's attributes
    forceStringNoCtx,
    forceBool,
    coerceToStorePath,
    decodedText,

    -- * Platform
    currentSystemStr,
  )
where

import Control.Monad (foldM, foldM_, forM_, guard, mfilter, unless, void, when, (>=>))
import qualified Crypto.Hash as CH
import qualified Data.Array as Array
import Data.Bits (toIntegralSized, xor, (.&.), (.|.))
import qualified Data.ByteArray as BA
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.Char (chr, digitToInt, isAsciiLower, isAsciiUpper, isDigit, isHexDigit, isOctDigit)
import Data.Either (fromRight, partitionEithers)
import Data.Foldable (toList, traverse_)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Int (Int64)
import Data.List (find, sort, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, listToMaybe, maybeToList)
import Data.Sequence (Seq (..))
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Read as TR
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Data.Void (Void)
import Data.Word (Word32, Word8)
import Foreign.Ptr (Ptr)
import Nix.Derivation (Derivation (..), DerivationOutput (..), drvExtension, drvFile, drvFileATerm, drvFileDerivation, drvFilePath, fixedOutputModulo, inputAddressed, inputAddressedModulo, textToPlatform, toATermForHash)
import Nix.Derivation.Options (AttributeRefusal (..), DerivationAttrs (..), attributeContext, derivationOptions, environmentAttrs)
import Nix.Derivation.StructuredAttrs (StructuredAttrs (..), encodeStructuredAttrs, structuredAttrsKey)
import Nix.DrvName (drvNameDash)
import Nix.Eval.AllocSite (EnvSite (..), SetSite (..))
import Nix.Eval.Builtin (Builtin, builtinName)
import qualified Nix.Eval.Builtin as Builtin
import Nix.Eval.CBytecode (attrkeyDynamic, attrkeyStatic, attrsPlain, attrsRec, attrsRecOverrides, cbcArg1, cbcArg2, cbcArg3, cbcCountedPayload, cbcData, cbcFlags, cbcOpcode, cbcShortArg, cbcString, cbcStringBytes, cbcStringText, shownpartPath, shownpartText, strpartInterp, strpartLit, pattern OpApp, pattern OpAssert, pattern OpAttrs, pattern OpBinary, pattern OpHasAttr, pattern OpIf, pattern OpLambda, pattern OpLet, pattern OpList, pattern OpLitBool, pattern OpLitFloat, pattern OpLitInt, pattern OpLitNull, pattern OpLitPath, pattern OpLitStr, pattern OpPathStr, pattern OpPos, pattern OpResolvedVar, pattern OpSelect, pattern OpStr, pattern OpUnary, pattern OpVar, pattern OpWith, pattern OpWithVar)
import Nix.Eval.CData (MonadCData)
import Nix.Eval.CLambda (LambdaCode (..))
import Nix.Eval.CList (CList, clistDrop, clistIndex)
import Nix.Eval.CStr (cstrText)
import Nix.Eval.CThunk (CThunkPtr, cthunkState)
import Nix.Eval.CanonPath (canonBaseName, canonDirName, canonPath, canonPathValue)
import Nix.Eval.Compile (BcBinding (..), BcBindingCounts (..), BcBindings (..), BcCaptureInfo (..), BcInheritedName (..), BcShares (..), decodeBcBindings, decodeBcCaptureInfo, decodeBcFormals, decodeBinaryOp, decodeUnaryOp, foldBcBindings, foldBcInheritedNames, foldBcShares, lambdaCodeBody, lambdaCodeFormalPositions, lambdaCodeName, lambdaCodePos, nameLambdaCode, reassembleDouble, reassembleInt64)
import Nix.Eval.Context (contextIsEmpty, encodedElement, extractAllOutputRefs, extractInputDrvs, extractInputSrcs, firstContextDisplayed, inUpstreamOrder, plainContext)
import Nix.Eval.EvalFormals (FormalDefault (..), hasDefault, lambdaNameText)
import Nix.Eval.Operator (ValueOp (..), addToFloat, addToInteger, assertEqual, evalBinary, evalUpdateChain, expectInt, expectedFailure, nixCompare, primAdd, primDiv, primMul, primSub, thunkPairEqual, updateLeftLine, updateOperand, updateRightLine)
import Nix.Eval.OrderedKeys (OrderedKeys, insertKey, keysInOrder, noKeys)
import Nix.Eval.Policy (PathRules, hostPathRules, isAbsolutePath)
import Nix.Eval.Print (Forcing (..), PrintOptions (..), XmlLocations (..), formatXmlFloat, printCell, printSymbol, printValue, printValueFrom)
import Nix.Eval.RealiseContext (ContextRefusal (..), PendingOrigin (..), contextRefusalMessage, contextRefusalTraces, findFileRefusalMessage)
import Nix.Eval.SourcePos (PosIdx (..), RecordedPos (..), inDerivationWrapper, lookupPos, noPos, printPos)
import Nix.Eval.StringInterp (CoercePath, Coercion (..), PeelRoute (..), ToStringResult (..), coerceToString, coerceToStringIn, peelToStringOutPath)
import Nix.Eval.Symbol (Symbol (..), symbolIntern, symbolText, symbolsInterned)
import Nix.Eval.Types
  ( AttrEntry (..),
    AttrSet (..),
    BuiltinArg (..),
    CAttrSet,
    Env (..),
    ErrorStream (..),
    EvalFormal (..),
    EvalFormals (..),
    EvalPolicy (..),
    HeldBytes (..),
    InputStream (..),
    MonadEval (..),
    NixValue (..),
    PathExistence (..),
    Pending (..),
    ProgramResult (..),
    ProgramRun (..),
    PureEval,
    StringContext (..),
    StringContextElement (..),
    Thunk (..),
    attrSetElems,
    attrSetEntries,
    attrSetFindName,
    attrSetFoldM,
    attrSetFromMap,
    attrSetFromSymbolEntries,
    attrSetFromSymbolEntriesSizedFor,
    attrSetFromSymbols,
    attrSetKeys,
    attrSetLookup,
    attrSetLookupEntry,
    attrSetLookupSymbol,
    attrSetLookupSymbolEntry,
    attrSetMapWithKey,
    attrSetMember,
    attrSetMemberSymbol,
    attrSetNull,
    attrSetRemoveKeys,
    attrSetSize,
    attrSetToAscEntries,
    attrSetToAscList,
    attrSetToMap,
    buildBcCaptureEnv,
    buildCAttrSetKeys,
    bytesToTextLossy,
    cheapThunkBc,
    clistFromThunks,
    clistLen,
    clistThunks,
    compile,
    compileSource,
    emptyContext,
    emptyEnv,
    envLookup,
    envLookupResolved,
    envSlotCells,
    envWithScopesRaw,
    evalFails,
    evaluated,
    fillCAttrSetValues,
    flatCAttrSet,
    frameThunkBc,
    heldString,
    mkApply2Thunk,
    mkApplyThunk,
    mkStr,
    mkStrBytes,
    mkThunkBc,
    newEnv,
    newScopeEnv,
    pushLazyWithScope,
    readComputed,
    readThunkValue,
    readThunkValueOrKind,
    resolveWithScopeAt,
    runProgram,
    runPureEval,
    shareSlot,
    storePathOrThrow,
    tieFrame,
    typeName,
    typeOfValue,
    unrestrictedPolicy,
    warnMessage,
    withScopeAt,
    pattern ThunkComputed,
  )
import Nix.ExperimentalFeature (ExperimentalFeature, FeatureSet, caDerivationsFeature, dynamicDerivationsFeature, flakesFeature, gitHashingFeature, impureDerivationsFeature, requireFeature, verifiedFetchesFeature)
import Nix.Expr.Print (builderText)
import Nix.Expr.Resolve (undefinedVariableMessage)
import Nix.Expr.Types
  ( BinaryOp (..),
    Expr (..),
    UnaryOp (..),
    overridesName,
  )
import Nix.Fetch.Archive (FetchFailure (..))
import Nix.Fetch.Attrs (AttrValue (..), Attrs, maybeBoolAttr, maybeIntAttr, maybeStrAttr, strAttr)
import Nix.Fetch.GitConvert (PathAttributes, asksIndexCarriageReturn, blobObjectId, cleaning, convertLineEndings, objectFormat, refusesContent, unspecifiedAttributes, withoutIdent)
import Nix.Fetch.Input (Input (..), InputContext (..), TreeRequirement (..), inputFromAttrs, inputNarHash, inputRev, inputToUrlString, isNullRev, matchesRefRegex, tarballInputUrl, tarballUrl)
import Nix.Fetch.Submodule (Submodule (..), commitSubmodules, isRelativeUrl, submoduleAttrs, submoduleUrl)
import Nix.Fetch.Url (Checked, refuse, renderUrl, resolvePseudoUrl, runChecked)
import qualified Nix.Fetch.Url as Url
import Nix.Fetch.WorkTree (Comparison (..), EntryOutcome (..), EntryState (..), IndexEntry (..), TreeEntry (..), WorkTreeFiles, WorkTreeSettings (..), blobAnswers, blobsHoldingCr, entryComparison, executablePaths, indexDiffersFromHead, indexEntries, isRegularFile, pathAttributes, pathBytes, readBlobAnswers, settledState, treeEntries, workTreeListing, workTreeSettings)
import Nix.Flake.Ref (FlakeRef, flakeRefAttrs, flakeRefFromAttrs, flakeRefToString, parseFlakeRef)
import Nix.Hash (FileIngestionMethod (..), bytesToHexText, fileIngestionPrefix, fixedOutputReferences, hashAlgoRefusal, hashPlaceholder, makeFixedOutputPath, makeFixedOutputPathWithReferences, parseAnyHash, parseHashAlgo, parseHashAlgoOpt, sha256Digest)
import Nix.Host (currentHost)
import Nix.HostPath (hostNarTargets, narLinkTarget)
import Nix.Json (IntegerRange (..), Json (..), JsonBuilder (..), JsonRefusal (..), parseJsonBytesInto, renderJson)
import Nix.Logger (Level (..))
import Nix.Parser (InternedNames (..), ParsedSource)
import Nix.Refusal (Refusal (..), refusalText)
import Nix.Store.Path (StorePath (spHash, spName), StorePathNameError (..), checkStorePathName, defaultStoreDir, defaultStoreDirText, isNixBase32Char, parseStorePath, parseStorePathBaseName, parseStorePathPrefix, storePathFromBaseName, storePathHashLen, storePathNameReasonText, storePathNameUpstreamText, storePathToText)
import Nix.Store.Path.Internal (maskedOutputPath)
import qualified NovaCache.Base32 as Nix32
import qualified NovaCache.Base64 as B64
import qualified NovaCache.NAR as NAR
import NovaCache.NAR.Stream (narMaxDepth)
import System.IO.Unsafe (unsafePerformIO)
import qualified System.Info
import Text.Regex.TDFA (matchAllText)
import qualified Text.Regex.TDFA as RE
import Text.Regex.TDFA.ByteString ()

-- | Evaluate a Nix expression in an environment.
-- Compiles the expression to bytecode and dispatches to 'evalBytecode'.
-- Its names are interned in the order the compiler meets them; source
-- goes through 'evalParsed', which interns them in upstream's order.
eval :: (MonadEval m) => Env -> Expr -> m NixValue
eval env expr = compile expr >>= evalBytecode env

-- | The session's symbol table as it stands, for a parse that interns
-- into it ('Nix.Parser.parseNixWithScope'), as upstream parses into its
-- evaluator's table: what the session has parsed and evaluated so far
-- placed the names it holds.  It is read only while the session lasts
-- ('Nix.Eval.Symbol.symbolsInterned').
sessionNames :: (MonadCData m) => m InternedNames
sessionNames = (\interned -> InternedNames (fmap unSymbol . interned)) <$> symbolsInterned

-- | Evaluate parsed source in the environment the action builds: its
-- names are interned in the order upstream's parser interns them, it
-- compiles, and only then is the environment built and the code run as
-- under 'eval'.  Upstream interns no string, so a program's names keep
-- their parse order whatever strings its environment binds; building the
-- environment after the compile keeps the program's names ahead of the
-- strings and names that building it interns here.
evalParsed :: (MonadEval m) => m Env -> ParsedSource -> m NixValue
evalParsed makeEnv parsed = do
  code <- compileSource parsed
  env <- makeEnv
  evalBytecode env code

-- | Force a thunk to a value.
--
-- Delegates to 'forceThunk' which is a 'MonadEval' method - this
-- allows IO evaluators to implement memoization (caching the result
-- after the first force) while pure evaluators simply re-evaluate.
force :: (MonadEval m) => Thunk -> m NixValue
force = forceThunk runPending

-- | Do what a pending thunk holds: run its code, or make its deferred
-- application.  An application opens its call frame and forces its
-- function inside it, as upstream's @forceValue@ on an app value is a
-- @callFunction@ that forces the function after the depth check.  One
-- of two arguments applies the function to the first in a second frame,
-- as the inner of upstream's two nested app values does, and keeps that
-- application's value in the thunk before applying it to the second
-- ('keepInnerApplication'), as the inner app value holds it once forced.
runPending :: (MonadEval m) => Thunk -> Pending -> m NixValue
runPending _ (PendingCode env bcIdx) = evalBytecode env bcIdx
runPending _ (PendingApply fn arg) = withCallFrame (force fn >>= callCell arg)
runPending cell (PendingApply2 fn first second) =
  withCallFrame $ do
    inner <- withCallFrame (force fn >>= callCell first)
    keepInnerApplication cell inner
    callCell second inner

-- | Strict UTF-8 decode at a Text-typed boundary (attr names, filesystem
-- paths, algorithm names, ...).  A Nix string is a byte string; where the
-- implementation needs 'Text', invalid UTF-8 is a clean eval error - never
-- a lossy replacement, which would smuggle a DIFFERENT string through an
-- identity-bearing boundary.
decodedText :: (MonadEval m) => Text -> BS.ByteString -> m Text
decodedText what bytes = case TE.decodeUtf8' bytes of
  Right t -> pure t
  Left _ -> throwEvalError (what <> ": invalid UTF-8 in string")

-- | Evaluate a bytecode instruction by index.
-- This is the primary evaluator - reads opcodes from the C bytecode
-- store and dispatches.  All recursive evaluation goes through this
-- function, never through 'eval' directly.
evalBytecode :: (MonadEval m) => Env -> Word32 -> m NixValue
evalBytecode env bcIdx =
  cbcOpcode bcIdx >>= \case
    OpLitInt -> VInt . uncurry reassembleInt64 <$> literalWords bcIdx
    OpLitFloat -> VFloat . uncurry reassembleDouble <$> literalWords bcIdx
    OpLitBool -> VBool . (/= 0) <$> cbcShortArg bcIdx
    OpLitNull -> pure VNull
    OpLitStr -> cbcArg1 bcIdx >>= cbcString >>= heldString
    OpLitPath -> do
      code <- cbcArg1 bcIdx >>= cbcString
      text <- cstrText code
      resolved <- resolvePathLiteral text
      pure (VPathHeld resolved (if resolved == text then HeldStr code else NotHeld))
    OpStr -> evalBcStr env bcIdx
    OpPathStr -> evalBcPathStr env bcIdx
    OpVar -> cbcArg1 bcIdx >>= evalVar env . Symbol
    OpWithVar -> cbcArg1 bcIdx >>= evalWithVar env . Symbol
    OpResolvedVar -> resolvedVarCell env bcIdx >>= force
    OpAttrs -> evalBcAttrs env bcIdx
    OpList -> evalBcList env bcIdx
    OpSelect -> evalBcSelect env bcIdx
    OpHasAttr -> evalBcHasAttr env bcIdx
    OpApp -> evalBcApp env bcIdx
    OpLambda -> evalBcLambda env bcIdx
    OpLet -> evalBcLet env bcIdx
    -- The condition through evalBool, as upstream's ExprIf::eval
    -- evaluates it (eval.cc at 2.36.0), under the line it gives it.
    OpIf -> do
      condIdx <- cbcArg1 bcIdx
      evalBool "while evaluating a branch condition" env condIdx >>= \case
        True -> cbcArg2 bcIdx >>= evalBytecode env
        False -> cbcArg3 bcIdx >>= evalBytecode env
    OpWith -> do
      scopeIdx <- cbcArg1 bcIdx
      bodyIdx <- cbcArg2 bcIdx
      -- Lazy with: defer forcing the scope until a WITH_VAR lookup
      -- actually needs it.  This is critical for nixpkgs where
      -- all-packages.nix uses `with pkgs;` inside a fixpoint -
      -- eagerly forcing the scope would blackhole.
      scopeThunk <- cheapThunkBc env scopeIdx
      withEnv <- pushLazyWithScope scopeThunk env
      evalBytecode withEnv bodyIdx
    -- The condition through evalBool, as upstream's ExprAssert::eval
    -- evaluates it (eval.cc at 2.36.0), under the line it gives it.
    OpAssert -> do
      condIdx <- cbcArg1 bcIdx
      evalBool "in the condition of the assert statement" env condIdx >>= \case
        True -> cbcArg2 bcIdx >>= evalBytecode env
        -- A failed assert is catchable by tryEval (upstream
        -- AssertionError).
        False -> failedAssertion env bcIdx condIdx
    OpUnary -> do
      flags_ <- cbcFlags bcIdx
      operandIdx <- cbcArg1 bcIdx
      case decodeUnaryOp flags_ of
        -- Upstream's parser turns @-e@ into @__sub 0 e@ (parser.y at
        -- 2.24.9), and the resolver leaves the negation only where that
        -- name is the builtin ('Nix.Expr.Resolve.resolveVars'), so
        -- negation is builtins.sub with 0 on the left in every respect, a
        -- call frame around the operand's forcing included:
        -- minBound reports the checked subtraction's overflow, a float zero
        -- comes out positive, and a non-number fails sub's forceInt on its
        -- second argument.
        Just OpNegate -> withCallFrame (evalBytecode env operandIdx >>= primSub (VInt 0))
        Just OpNot -> boolValue . not <$> evalBool notArgumentLine env operandIdx
        Nothing -> corruptBytecode "unary operator tag" flags_
    OpBinary -> evalBcBinary env bcIdx
    OpPos -> cbcArg1 bcIdx >>= positionValue . PosIdx
    opcode -> corruptBytecode "opcode" opcode

-- | The cell of a variable the resolver bound to a slot
-- ('OpResolvedVar'): its level and index are the instruction's.
{-# INLINE resolvedVarCell #-}
resolvedVarCell :: (MonadEval m) => Env -> Word32 -> m Thunk
resolvedVarCell env bcIdx = do
  level <- cbcArg1 bcIdx
  idx <- cbcArg2 bcIdx
  envLookupResolved level idx env

-- | Force a cell inside what a construct does with a failure of the
-- force, the line of context it adds, say.  A cell that holds its value
-- already is read as it is: nothing in the read can fail, so nothing is
-- set up to catch a failure.
{-# INLINE forceUnder #-}
forceUnder :: (MonadEval m) => (m NixValue -> m NixValue) -> Thunk -> m NixValue
forceUnder context cell@(Thunk ptr) = do
  state <- cthunkState ptr
  if state == ThunkComputed then readComputed ptr else context (force cell)

-- | Evaluate an instruction inside what a construct does with a failure
-- of the evaluation, as upstream's @Expr::eval@ with an error context
-- evaluates the expression inside a @try@ (eval.cc at 2.36.0).  Upstream's
-- @try@ costs nothing until something fails, and what is set up here
-- costs something, so an instruction that cannot fail is evaluated with
-- nothing around it ('evaluatesNothing'), and a variable bound to a slot
-- is the force of its cell ('forceUnder'), which cannot fail once the
-- cell holds its value.
{-# INLINE evalBytecodeUnder #-}
evalBytecodeUnder :: (MonadEval m) => (m NixValue -> m NixValue) -> Env -> Word32 -> m NixValue
evalBytecodeUnder context env bcIdx =
  cbcOpcode bcIdx >>= \case
    OpResolvedVar -> resolvedVarCell env bcIdx >>= forceUnder context
    opcode
      | evaluatesNothing opcode -> evalBytecode env bcIdx
      | otherwise -> context (evalBytecode env bcIdx)

-- | Whether the evaluation of an instruction with this opcode evaluates
-- nothing else: a literal other than a path, which is resolved against
-- the base directory or the home directory and which the policy can
-- refuse, a list, which makes its elements' cells and leaves them
-- unevaluated ('cheapThunkBc'), and a function, which reads the cells it
-- captures without forcing them.  Such an evaluation can neither fail,
-- nor trace, nor force anything, nor do IO, so nothing can tell its value
-- from a thunk of it: a context need not be set up around it
-- ('evalBytecodeUnder'), and a builtin's partial application holds the
-- value ('heldArgBc').  An interpolated string forces what it
-- interpolates, and is not one.
evaluatesNothing :: Word8 -> Bool
evaluatesNothing opcode =
  opcode == OpLitInt
    || opcode == OpLitFloat
    || opcode == OpLitBool
    || opcode == OpLitNull
    || opcode == OpLitStr
    || opcode == OpList
    || opcode == OpLambda

-- | The failure of an assert whose condition is false, upstream's
-- @ExprAssert::eval@ (eval.cc at 2.36.0): it names the condition as
-- upstream prints it ('assertionText').  A condition that is an @==@ is
-- first explained: both operands are evaluated again and compared for
-- the first difference ('assertEqual'), which is the failure where there
-- is one, under a line naming the condition.  Upstream adds that line to
-- an @AssertionError@ alone, so a failure @builtins.tryEval@ does not
-- catch, such as the comparison running out of call depth, goes without
-- it.
failedAssertion :: (MonadEval m) => Env -> Word32 -> Word32 -> m a
failedAssertion env bcIdx condIdx = do
  shown <- assertionText bcIdx
  opcode <- cbcOpcode condIdx
  flags_ <- cbcFlags condIdx
  case (opcode, decodeBinaryOp flags_) of
    (OpBinary, Just OpEq) -> addThrownTrace ("while evaluating the condition of the assertion '" <> shown <> "'") $ do
      left <- cbcArg1 condIdx >>= evalBytecode env
      right <- cbcArg2 condIdx >>= evalBytecode env
      assertEqual force left right
    _ -> pure ()
  throwCatchableError ("assertion '" <> shown <> "' failed")

-- | The condition of the assert at an instruction as upstream's
-- @Expr::show@ prints it ('shownPartsText').
assertionText :: (MonadEval m) => Word32 -> m Text
assertionText bcIdx = do
  (count, dataOff) <- cbcCountedPayload bcIdx =<< cbcArg3 bcIdx
  shownPartsText count dataOff

-- | An expression as upstream's @Expr::show@ prints it, from the given
-- number of parts at a data offset: the parts the parser printed
-- ('Nix.Expr.Show.shownExpr'), a path literal among them as the path its
-- value holds ('resolvePathLiteral').
shownPartsText :: (MonadEval m) => Int -> Word32 -> m Text
shownPartsText count dataOff = builderText . mconcat <$> traverse part (take count (iterate (+ 2) dataOff))
  where
    part off = do
      tag <- cbcData off
      index <- cbcData (off + 1)
      shownPart tag index
    shownPart tag index
      | tag == shownpartText = BB.byteString <$> cbcStringBytes index
      | tag == shownpartPath = TE.encodeUtf8Builder <$> (cbcStringText index >>= resolvePathLiteral)
      | otherwise = corruptBytecode "printed part tag" tag

-- | The two 32-bit words of an integer or float literal, low word first.
literalWords :: (MonadCData m) => Word32 -> m (Word32, Word32)
literalWords bcIdx = (,) <$> cbcArg1 bcIdx <*> cbcArg2 bcIdx

-- ---------------------------------------------------------------------------
-- Bytecode helpers
-- ---------------------------------------------------------------------------

-- | The error for a value the compiler never writes where the evaluator
-- reads one (@what@ names the field), which only a corrupt bytecode store
-- holds.  It is an eval error, so @builtins.tryEval@ does not catch it.
corruptBytecode :: (MonadEval m, Show tag) => Text -> tag -> m a
corruptBytecode what tag = throwEvalError ("corrupt bytecode: unknown " <> what <> " " <> T.pack (show tag))

-- | Fold over bindings ('foldBcBindings'), or fail on a binding or key tag
-- the compiler never writes.  Inlined, so that each caller's step is a known
-- function rather than a closure allocated every time the instruction
-- runs, and each caller's step has an INLINE pragma, so that a binding's
-- fields reach it without the binding being allocated.
foldBindings :: (MonadEval m) => (acc -> BcBinding -> m acc) -> acc -> BcBindings -> m acc
foldBindings = foldBcBindings corruptBytecode
{-# INLINE foldBindings #-}

-- | Continue with the capture info at a data offset, or fail on a capture
-- tag the compiler never writes.  Inlined, as 'foldBindings' is.
withBcCaptureInfo :: (MonadEval m) => Word32 -> (BcCaptureInfo -> m a) -> m a
withBcCaptureInfo captureOff next =
  decodeBcCaptureInfo captureOff >>= either (corruptBytecode "capture info tag") next
{-# INLINE withBcCaptureInfo #-}

-- | Evaluate a binary operation from bytecode, with short-circuit
-- support for &&, ||, ->.
evalBcBinary :: (MonadEval m) => Env -> Word32 -> m NixValue
evalBcBinary env bcIdx0 = do
  flags_ <- cbcFlags bcIdx0
  leftIdx <- cbcArg1 bcIdx0
  rightIdx <- cbcArg2 bcIdx0
  case decodeBinaryOp flags_ of
    Just op ->
      let operate valueOp = do
            leftVal <- evalBytecode env leftIdx
            rightVal <- evalBytecode env rightIdx
            evalBinary force valueOp leftVal rightVal
          -- Each operand under the line naming it, which a failure while
          -- the operand is evaluated gains, as upstream's @Expr::eval@ with
          -- an error context adds it (eval.cc at 2.36.0).
          operateNamed valueOp leftLine rightLine = do
            leftVal <- addErrorTrace leftLine (evalBytecode env leftIdx)
            rightVal <- addErrorTrace rightLine (evalBytecode env rightIdx)
            evalBinary force valueOp leftVal rightVal
          updateOperandAt (line, idx) = updateOperand line (evalBytecode env idx)
       in case op of
            OpAnd -> evalShortCircuitAnd env leftIdx rightIdx
            OpOr -> evalShortCircuitOr env leftIdx rightIdx
            OpImpl -> evalShortCircuitImpl env leftIdx rightIdx
            OpAdd -> evalAddition (concatOperand env leftIdx) (concatOperand env rightIdx)
            OpEq -> operateNamed ValueEq "in the left operand of '=='" "in the right operand of '=='"
            OpNeq -> operateNamed ValueNeq "in the left operand of '!='" "in the right operand of '!='"
            OpConcat -> operateNamed ValueConcat "in the left operand of '++'" "in the right operand of '++'"
            -- Not through 'operate', which forces both operands before either
            -- is looked at: each operand of a chain is checked before the
            -- next is evaluated.
            OpUpdate -> updateChainOperands leftIdx rightIdx >>= evalUpdateChain . fmap updateOperandAt
            -- Upstream's parser makes these a call of a builtin (@__sub@,
            -- @__mul@ or @__div@; parser.y at 2.24.9), and the resolver
            -- leaves the operator only where that name is the builtin
            -- ('Nix.Expr.Resolve.resolveVars'), whose call costs a call
            -- frame while its operands are forced.
            OpSub -> withCallFrame (operate ValueSub)
            OpMul -> withCallFrame (operate ValueMul)
            OpDiv -> withCallFrame (operate ValueDiv)
            -- The comparisons are a call of @__lessThan@ ('lessThanCall'),
            -- and @<=@ and @>=@ the negation of one, an @ExprOpNot@ whose
            -- argument a failure in the call is under.  The negation is
            -- what makes NaN compare as upstream's does: @nan <= x@ and
            -- @nan >= x@ are true, where @nan < x@ and @nan > x@ are false.
            OpLt -> boolValue <$> lessThanCall env leftIdx rightIdx
            OpGt -> boolValue <$> lessThanCall env rightIdx leftIdx
            OpLte -> addErrorTrace notArgumentLine (boolValue . not <$> lessThanCall env rightIdx leftIdx)
            OpGte -> addErrorTrace notArgumentLine (boolValue . not <$> lessThanCall env leftIdx rightIdx)
    Nothing -> corruptBytecode "binary operator tag" flags_

-- | A call of upstream's @__lessThan@ builtin on two operands, as its
-- parser writes each comparison (parser.y at 2.24.9 and 2.36.0) where the
-- name is the builtin ('Nix.Expr.Resolve.resolveVars'): @a < b@ is
-- @__lessThan a b@, @a > b@ is @__lessThan b a@, @a <= b@ is
-- @!(__lessThan b a)@ and @a >= b@ is @!(__lessThan a b)@.  The call
-- costs a call frame while the operands are forced, and @prim_lessThan@
-- forces its first argument before its second (primops.cc), so @>@ and
-- @<=@ evaluate their right operand first.  The order of the two also
-- decides which value an incomparable pair names first.
lessThanCall :: (MonadEval m) => Env -> Word32 -> Word32 -> m Bool
lessThanCall env firstIdx secondIdx = withCallFrame $ do
  firstVal <- evalBytecode env firstIdx
  secondVal <- evalBytecode env secondIdx
  nixCompare force firstVal secondVal

-- | The operands of the chain of @//@ an update's two operands start,
-- first to last, each with the line naming it ('updateOperands').
updateChainOperands :: (MonadCData m) => Word32 -> Word32 -> m (NonEmpty (Text, Word32))
updateChainOperands leftIdx rightIdx =
  (<>) <$> updateOperands updateLeftLine leftIdx <*> updateOperands updateRightLine rightIdx

-- | The operands of the chain of @//@ an operand starts, first to last:
-- the operand itself, under the line given, or, for an update, its two
-- operands' own, each under the line naming it in that update, as
-- upstream's @evalForUpdate@ queues a chain, descending into an operand
-- only when it is an @ExprOpUpdate@, and naming the operand it does not
-- descend into (eval.cc at 2.36.0).  Parentheses make no node, so a chain
-- however they group it is one.
updateOperands :: (MonadCData m) => Text -> Word32 -> m (NonEmpty (Text, Word32))
updateOperands line bcIdx = do
  opcode <- cbcOpcode bcIdx
  flags_ <- cbcFlags bcIdx
  case (opcode, decodeBinaryOp flags_) of
    (OpBinary, Just OpUpdate) -> do
      leftIdx <- cbcArg1 bcIdx
      rightIdx <- cbcArg2 bcIdx
      updateChainOperands leftIdx rightIdx
    _ -> pure ((line, bcIdx) :| [])

-- | An operand of @+@, or a piece a string interpolates, evaluated as
-- upstream's @ExprConcatStrings::eval@ evaluates each (eval.cc at
-- 2.36.0): a failure while it is evaluated gains the line naming it.  The
-- coercion that follows is not under the line: its refusal is under a line
-- of its own ('coerceConcatOperand').
concatOperand :: (MonadEval m) => Env -> Word32 -> m NixValue
concatOperand env idx = addErrorTrace "in an operand of '+'" (evalBytecode env idx)

-- | An operand of a @+@ whose sum is no number, or a piece a string or
-- path interpolates, coerced to a string as upstream's
-- @ExprConcatStrings::eval@ coerces each (eval.cc at 2.36.0): strictly, a
-- path as the 'CoercePath' given makes it, and a refusal under the line
-- naming a path segment, whether the result is a string or a path.  Only
-- the coercion's own refusal is under the line ('coerceToStringIn'), that
-- of what a set's @outPath@ or @__toString@ gives included, not a failure
-- to peel the set or to copy a path to the store.
coerceConcatOperand :: (MonadEval m) => CoercePath m -> NixValue -> m (BS.ByteString, StringContext)
coerceConcatOperand coercePath =
  coerceToStringIn (Just "while evaluating a path segment") CoerceBasic force applyCell coercePath . pure

-- | @+@, as upstream's @ExprConcatStrings::eval@ runs it over two operands
-- (eval.cc at 2.24.9, the same in 2.36.0).  The left operand is evaluated
-- and dealt with before the right is evaluated, and its type alone decides
-- what @+@ means: an integer or float makes it arithmetic, a path makes the
-- result a path, and anything else makes it string concatenation, each
-- operand coerced strictly (no numbers, Booleans, null or lists), with
-- upstream's message and line for a value that does not coerce
-- ('coerceConcatOperand').  So @{} + throw "b"@ fails on the set without
-- evaluating the throw, and @true + 1@ is a coercion failure, not a
-- refused addition.  A path on the left is coerced like any other left
-- operand, in the coercion's level of call depth, before the right is
-- evaluated.
--
-- Only a string on the left copies a path into the store, as upstream
-- copies only when the first operand is a string: @"x" + ./src@ carries
-- the source's store path in its context, while @{ outPath = ./src; } +
-- "x"@ is the path's own text with no context.  A path on the left
-- appends the right operand's text without a copy, and a right operand
-- carrying string context is refused, since a path value cannot keep the
-- reference.  Paths are Text here, so the appended bytes must decode.
evalAddition :: (MonadEval m) => m NixValue -> m NixValue -> m NixValue
evalAddition evalLeft evalRight =
  evalLeft >>= \case
    VInt a -> evalRight >>= addToInteger a
    VFloat a -> evalRight >>= addToFloat a
    left -> do
      let coercePath = case left of
            VStr {} -> coercePathToStore
            _ -> coercePathVerbatim
          coerce = coerceConcatOperand coercePath
      (leftStr, leftCtx) <- coerce left
      (rightStr, rightCtx) <- evalRight >>= coerce
      case left of
        VPath _ -> do
          unless (contextIsEmpty rightCtx) $
            throwEvalError "a string that refers to a store path cannot be appended to a path"
          VPath . canonPathValue <$> decodedText "path concatenation" (leftStr <> rightStr)
        _ -> pure (VStr (leftStr <> rightStr) (leftCtx <> rightCtx))

-- | An operand that must be a Boolean, as upstream's @evalBool@ evaluates
-- one (eval.cc at 2.36.0): a failure while it is evaluated, and its
-- refusal of a value that is not a Boolean, gain the line naming it.
evalBool :: (MonadEval m) => Text -> Env -> Word32 -> m Bool
evalBool line env idx =
  evalBytecodeUnder (addErrorTrace line) env idx >>= \case
    VBool b -> pure b
    other -> addErrorTrace line (expectedFailure "a Boolean" other)

-- | Bytecode short-circuit &&, each operand through 'evalBool', here and
-- in @||@ and @->@.
evalShortCircuitAnd :: (MonadEval m) => Env -> Word32 -> Word32 -> m NixValue
evalShortCircuitAnd env leftIdx rightIdx =
  evalBool "in the left operand of '&&'" env leftIdx >>= \case
    False -> pure (VBool False)
    True -> boolValue <$> evalBool "in the right operand of '&&'" env rightIdx

-- | Bytecode short-circuit ||
evalShortCircuitOr :: (MonadEval m) => Env -> Word32 -> Word32 -> m NixValue
evalShortCircuitOr env leftIdx rightIdx =
  evalBool "in the left operand of '||'" env leftIdx >>= \case
    True -> pure (VBool True)
    False -> boolValue <$> evalBool "in the right operand of '||'" env rightIdx

-- | Bytecode short-circuit ->
evalShortCircuitImpl :: (MonadEval m) => Env -> Word32 -> Word32 -> m NixValue
evalShortCircuitImpl env leftIdx rightIdx =
  evalBool "in the left operand of '->'" env leftIdx >>= \case
    False -> pure (VBool True)
    True -> boolValue <$> evalBool "in the right operand of '->'" env rightIdx

-- | A Boolean as a value: one of the two constants GHC makes once, where
-- @VBool b@ would allocate a value each time.
boolValue :: Bool -> NixValue
boolValue b = if b then VBool True else VBool False

-- | The line upstream puts a failure in the argument of @!@ under
-- (@ExprOpNot::eval@, eval.cc at 2.36.0), and any failure in a comparison
-- by @<=@ or @>=@, its operands' included, which its parser makes the
-- negation of a comparison.
notArgumentLine :: Text
notArgumentLine = "in the argument of '!'"

-- | Evaluate a concatenation from the bytecode data buffer: a
-- double-quoted or an indented string upstream's parser makes an
-- @ExprConcatStrings@ of ("Nix.Expr.ParsedString"), where a string that
-- is one value is an 'OpLitStr'.  Its pieces are coerced one after
-- another ('evalBcPieces'), a path among them copied to the store.
evalBcStr :: (MonadEval m) => Env -> Word32 -> m NixValue
evalBcStr env bcIdx0 = do
  (count, dataOff) <- countedPayload1 bcIdx0
  pieces <- evalBcPieces coercePathToStore env count dataOff
  pure (VStr (BS.concat (map fst pieces)) (foldMap snd pieces))

-- | An instruction's payload count and data offset, from the offset in
-- its first argument ('cbcCountedPayload').
countedPayload1 :: (MonadCData m) => Word32 -> m (Int, Word32)
countedPayload1 bcIdx = cbcCountedPayload bcIdx =<< cbcArg1 bcIdx

-- | Evaluate an interpolated path literal from the bytecode data
-- buffer.  The pieces concatenate with no separator, each interpolated
-- value coerced as a path segment, and the whole resolves like a plain
-- path literal - absolutized if still relative, @~\/@ expanded, and
-- canonicalized, so a @..@ or a slash arriving at runtime collapses
-- textually, matching upstream (verified against nix-instantiate
-- 2.33.2: @let v = "a\/.."; in .\/${v}@ is the base directory itself).
evalBcPathStr :: (MonadEval m) => Env -> Word32 -> m NixValue
evalBcPathStr env bcIdx0 = do
  (count, dataOff) <- countedPayload1 bcIdx0
  pieces <- evalBcPieces coercePathVerbatim env count dataOff
  unless (all (contextIsEmpty . snd) pieces) $
    throwEvalError "a string that refers to a store path cannot be appended to a path"
  text <- decodedText "path literal" (BS.concat (map fst pieces))
  VPath <$> resolvePathLiteral text

-- | The pieces of a concatenation, the count given from a data offset
-- on, each two words: a tag and, under 'strpartLit', the index of a
-- string of the code's, or under 'Nix.Eval.CBytecode.strpartInterp' a
-- bytecode index.  Upstream's @ExprConcatStrings::eval@ (eval.cc at
-- 2.36.0) evaluates a piece and coerces it before it evaluates the next,
-- a literal piece like any other, and a coercion takes a level of call
-- depth.  So a concatenation that starts with text is refused at the
-- ceiling before anything it interpolates is evaluated.  A piece it
-- interpolates is evaluated and coerced as an operand of @+@
-- ('concatOperand', 'coerceConcatOperand').
--
-- The context comes back with each piece, since a path refuses a piece
-- carrying one only once every piece has coerced ('evalBcPathStr').
evalBcPieces :: (MonadEval m) => CoercePath m -> Env -> Int -> Word32 -> m [(BS.ByteString, StringContext)]
evalBcPieces _ _ 0 _ = pure []
evalBcPieces coercePath env n off = do
  tag <- cbcData off
  val <- cbcData (off + 1)
  piece <- decodePiece tag val
  rest <- evalBcPieces coercePath env (n - 1) (off + 2)
  pure (piece : rest)
  where
    decodePiece tag val
      | tag == strpartLit = cbcStringBytes val >>= withCallFrame . pure . (,emptyContext)
      | tag == strpartInterp = concatOperand env val >>= coerceConcatOperand coercePath
      | otherwise = corruptBytecode "string part tag" tag

-- | Evaluate a list from bytecode data buffer.
evalBcList :: (MonadEval m) => Env -> Word32 -> m NixValue
evalBcList env bcIdx0 = do
  (count, dataOff) <- countedPayload1 bcIdx0
  children <- mapM (\i -> cbcData (dataOff + fromIntegral i) >>= cheapThunkBc env) [0 .. count - 1]
  VList <$> clistFromThunks (map unThunk children)

-- | Evaluate a function application from bytecode.  A source application
-- ('EApp') evaluates the function position outside the call frame and
-- everything after it inside, as upstream's @ExprCall::eval@ evaluates
-- @fun@ before @callFunction@ opens the frame.
evalBcApp :: (MonadEval m) => Env -> Word32 -> m NixValue
evalBcApp env bcIdx0 = do
  funcIdx <- cbcArg1 bcIdx0
  argIdx <- cbcArg2 bcIdx0
  evalBytecode env funcIdx >>= withCallFrame . callBc env argIdx

-- | Apply an evaluated function to the argument at a bytecode index,
-- inside the caller's frame ('callWith').
callBc :: (MonadEval m) => Env -> Word32 -> NixValue -> m NixValue
callBc env argIdx = callWith (cheapThunkBc env argIdx) (evalBytecode env argIdx) (heldArgBc env argIdx) (callBc env argIdx)

-- | The argument at a bytecode index as a builtin's partial application
-- holds it: the value of an instruction that evaluates nothing else
-- ('evaluatesNothing'), which no one can tell from a thunk of it, and the
-- cell ('cheapThunkBc') of any other, which the call that gives the
-- builtin its last argument forces if the builtin forces it.  Upstream
-- holds a literal's own value where this holds one, and a thunk of a
-- function or a list, which nothing can tell from its value either.
heldArgBc :: (MonadEval m) => Env -> Word32 -> m BuiltinArg
heldArgBc env argIdx =
  cbcOpcode argIdx >>= \case
    opcode
      | evaluatesNothing opcode -> ArgForced <$> evalBytecode env argIdx
      | otherwise -> ArgDeferred <$> cheapThunkBc env argIdx

-- | Apply an evaluated function to the argument in a cell, inside the
-- caller's frame ('callWith'): a deferred application's.
callCell :: (MonadEval m) => Thunk -> NixValue -> m NixValue
callCell cell = callWith (pure cell) (force cell) (pure (ArgDeferred cell)) (callCell cell)

-- | Apply an evaluated function to an argument inside the caller's frame,
-- the argument given as its cell, as its value, as a builtin's partial
-- application holds it, and as the application of another function to
-- it, a functor's second call; each is taken only where the function
-- takes it so.  The argument stays a cell for a lambda (the normal
-- laziness).  A builtin takes it as 'applyBuiltin' asks: evaluated,
-- without a cell, or as a cell, or as its partial application holds it.
-- Not recursive, and given its four arguments by 'callBc' and
-- 'callCell', so that it inlines into both and their actions are never
-- built as closures.
{-# INLINE callWith #-}
callWith :: (MonadEval m) => m Thunk -> m NixValue -> m BuiltinArg -> (NixValue -> m NixValue) -> NixValue -> m NixValue
callWith takeCell takeValue takeHeld callAgain = \case
  VLambda closureEnv formals code -> do
    argThunk <- takeCell
    extEnv <- matchFormals closureEnv formals code argThunk
    evalLambdaBody extEnv code
  VBuiltin builtin taken -> applyBuiltin builtin taken takeHeld $ \case
    ForceOnApply -> ArgForced <$> takeValue
    ForceOnUse -> ArgDeferred <$> takeCell
  funcVal@(VAttrs attrs) -> callFunctor funcVal attrs callAgain
  funcVal -> notAFunction funcVal

-- | Run the body of the function whose code a closure holds in the env a
-- call to it made.
{-# INLINE evalLambdaBody #-}
evalLambdaBody :: (MonadEval m) => Env -> LambdaCode -> m NixValue
evalLambdaBody extEnv code = lambdaCodeBody code >>= evalBytecode extEnv

-- | The refusal of a call to a value that is not a function, in
-- upstream's words, with the value as an error prints it.
notAFunction :: (MonadEval m) => NixValue -> m a
notAFunction value = do
  shown <- printValue PrintForError value
  throwEvalError ("attempt to call something which is not a function but " <> typeName value <> ": " <> shown)

-- | @builtins.tryEval e@: @{ success, value }@ with catchable errors
-- (a throw, a failed assert, and a search path lookup that matches no
-- entry - the kinds 'catchEvalError' recovers) mapped to @success = false@.
-- The catch must wrap the argument's forcing, so the argument is taken
-- unforced.  One that arrives already forced has nothing left to catch and is
-- success-wrapped, as upstream treats a value in WHNF.
builtinTryEval :: (MonadEval m) => BuiltinArg -> m NixValue
builtinTryEval arg = do
  result <- catchEvalError (argValue arg)
  valuesSet SetTryEval . Map.fromList $ case result of
    Right val -> [("success", VBool True), ("value", val)]
    Left _ -> [("success", VBool False), ("value", VBool False)]

-- | Evaluate a lambda literal from bytecode - returns VLambda.  Its
-- formals and capture info are decoded here, so that a corrupt tag fails
-- the instruction, and the value is built here too, rather than left as a
-- thunk holding them that would cost more than the value.  Building it
-- reads the captured slots without forcing them.  The closure holds the
-- instruction's index, which gives its body and position when a call or
-- the XML writer needs them.
evalBcLambda :: (MonadEval m) => Env -> Word32 -> m NixValue
evalBcLambda env bcIdx0 = do
  flags_ <- cbcFlags bcIdx0
  formalsOff <- cbcArg1 bcIdx0
  decodeBcFormals (corruptBytecode "formal default kind") flags_ formalsOff >>= \case
    Just formals -> do
      captureOff <- cbcArg3 bcIdx0
      withBcCaptureInfo captureOff $ \captureInfo -> do
        closureEnv <- buildBcCaptureEnv EnvClosure env captureInfo
        pure (VLambda closureEnv formals (LambdaCode bcIdx0))
    Nothing -> corruptBytecode "formals type" flags_

-- | Evaluate a select from bytecode, as upstream's @ExprSelect::eval@
-- does (eval.cc at 2.36.0).  The value selected from is evaluated first,
-- a failure there under 'selectingLine'.  Then each segment of the path
-- reads its name, forces the value it selects from and looks the name
-- up: with no default, a value that is not a set is refused under the
-- same line, and a set that lacks the name fails naming it as a symbol
-- prints ('missingAttrMessage'); with one, either evaluates the default
-- in the select's place ('selectRefused').  The value found at the end
-- is forced.  A failure of any of that gains the lines
-- 'selectionFailure' adds.
--
-- Upstream's @try@ costs nothing until something fails, where a catch
-- frame costs something here, so one is set up only around what can
-- fail: a name the path computes, the force of a cell that holds no
-- value yet, the default, and the failures the select raises itself.  A
-- static name, and a cell that holds its value, are read with nothing
-- around them.  Where the walk got, a 'SelectProgress', is made for the
-- ways that can fail from each segment after the first, once, whether or
-- not one fails: GHC builds the one value they share.
evalBcSelect :: (MonadEval m) => Env -> Word32 -> m NixValue
evalBcSelect env bcIdx = do
  targetIdx <- cbcArg1 bcIdx
  (pathLen, pathOff) <- cbcCountedPayload bcIdx =<< cbcArg2 bcIdx
  targetVal <- evalBytecodeUnder (addErrorTrace selectingLine) env targetIdx
  let -- The @n@th segment, at @off@, its name read, selecting from the
      -- value given, where the walk got as the progress says.
      {-# INLINE selectFrom #-}
      selectFrom progress n off name val = case val of
        VAttrs attrs ->
          attrSetLookupSymbol name attrs >>= \case
            Just cell -> found n (off + 2) attrs name cell
            Nothing -> selectRefused env bcIdx pathLen pathOff progress (missingSegment name)
        _ -> selectRefused env bcIdx pathLen pathOff progress (notASetSegment val)
      -- The @n@th name found, in the set given, its value in the cell,
      -- and the segment after it at @off@.  Strict, so that what it is
      -- given is passed unboxed, though only a failure reads the set.
      found !n !off !attrs !name !cell
        | n == pathLen = forced n attrs name cell
        | otherwise = do
            keyTag <- cbcData off
            next <-
              if keyTag == attrkeyStatic
                then Symbol <$> cbcData (off + 1)
                else underSelection env pathLen pathOff (FoundIn n attrs name) (resolveBcAttrKey env off)
            forced n attrs name cell >>= selectFrom (FoundIn n attrs name) (n + 1) off next
      -- The value in the cell of the @n@th name found, forced under the
      -- lines from there ('forceUnder').
      {-# INLINE forced #-}
      forced n attrs name = forceUnder (underSelection env pathLen pathOff (FoundIn n attrs name))
  first <- resolveBcAttrKeyUnder (underSelection env pathLen pathOff NothingFound) env pathOff
  selectFrom NothingFound 1 pathOff first targetVal

-- | What a select does where a segment's name is missing or the value it
-- selects from is not a set, under its lines from where the walk got:
-- with a default, evaluate the default in its place, and otherwise fail
-- as given.
selectRefused :: (MonadEval m) => Env -> Word32 -> Int -> Word32 -> SelectProgress -> m NixValue -> m NixValue
selectRefused env bcIdx pathLen pathOff progress failure = do
  hasDef <- (/= 0) <$> cbcFlags bcIdx
  if hasDef
    then cbcArg3 bcIdx >>= evalBytecodeUnder (underSelection env pathLen pathOff progress) env
    else underSelection env pathLen pathOff progress failure

-- | A select's failure where a set its path goes into lacks the name.
missingSegment :: (MonadEval m) => Symbol -> m a
missingSegment name = throwEvalError (missingAttrMessage (symbolText name))

-- | A select's refusal of a value its path goes into that is not a set,
-- under 'selectingLine', as upstream's @forceAttrs@ refuses it.
notASetSegment :: (MonadEval m) => NixValue -> m a
notASetSegment val = addErrorTrace selectingLine (expectedFailure "a set" val)

-- | The line upstream puts a failure under while a select evaluates the
-- value it selects from, and its refusal of a value it selects from that
-- is not a set (@ExprSelect::eval@, eval.cc at 2.36.0).
selectingLine :: Text
selectingLine = "while selecting an attribute"

-- | How far a select's walk down its path got: no name found yet, or
-- this many found, the last in this set under this name.
data SelectProgress
  = NothingFound
  | FoundIn !Int !AttrSet !Symbol

-- | An action of a select's walk inside what a failure of it gains, from
-- where the walk is ('selectionFailure').  The select's path has this
-- many segments, at this offset ('evalBcSelect').
underSelection :: (MonadEval m) => Env -> Int -> Word32 -> SelectProgress -> m a -> m a
underSelection env pathLen pathOff progress = handleEvalFailure (selectionFailure env pathLen pathOff progress)
{-# INLINE underSelection #-}

-- | The failure of a select's walk, raised again by the action given,
-- under the lines the @catch@ of upstream's @ExprSelect::eval@ adds
-- (eval.cc at 2.36.0): the line naming the whole path and, inside it,
-- once a name is found that a position outside the source of
-- @derivation@ defines, the line naming the path up to that name.  The
-- paths print as 'selectionText' prints them, the shorter first, as
-- upstream prints them.
selectionFailure :: (MonadEval m) => Env -> Int -> Word32 -> SelectProgress -> (forall b. m b) -> m a
selectionFailure env pathLen pathOff progress raise = do
  definition <- case progress of
    NothingFound -> pure Nothing
    FoundIn count attrs name -> do
      definedAt <- attrSetLookupSymbolEntry name attrs >>= maybe (pure Nothing) (lookupPos . entryPos)
      case definedAt of
        Just pos | not (inDerivationWrapper pos) -> Just <$> selectionText env pathLen pathOff count
        _ -> pure Nothing
  path <- selectionText env pathLen pathOff pathLen
  addErrorTrace ("while evaluating the attribute '" <> path <> "'") $
    maybe id (\upTo -> addErrorTrace ("from the definition of '" <> upTo <> "'")) definition raise

-- | The first @count@ segments of a select's path as upstream's
-- @showAttrSelectionPath@ prints them (eval.cc at 2.36.0), joined by
-- dots, each name as a symbol prints ('printSymbol').  A name the path
-- computes is evaluated again to print it, as upstream evaluates it, and
-- one that fails to evaluate prints as written, in an interpolation in
-- quotes: the parts the compiler put after the path's segments, one run
-- of them for each name the path computes.
selectionText :: (MonadEval m) => Env -> Int -> Word32 -> Int -> m Text
selectionText env pathLen pathOff count =
  T.intercalate "." <$> segments count pathOff (pathOff + 2 * fromIntegral pathLen)
  where
    segments :: (MonadEval m) => Int -> Word32 -> Word32 -> m [Text]
    segments 0 _ _ = pure []
    segments n off namesOff = do
      tag <- cbcData off
      (shown, nextNamesOff) <- segment tag off namesOff
      (shown :) <$> segments (n - 1) (off + 2) nextNamesOff
    segment tag off namesOff
      | tag == attrkeyStatic = (\sym -> (printSymbol (symbolText (Symbol sym)), namesOff)) <$> cbcData (off + 1)
      | tag == attrkeyDynamic = do
          partCount <- fromIntegral <$> cbcData namesOff
          let partsOff = namesOff + 1
              written = (\name -> "\"${" <> name <> "}\"") <$> shownPartsText partCount partsOff
          shown <- handleEvalFailure (const written) (printSymbol . symbolText <$> resolveBcAttrKey env off)
          pure (shown, partsOff + 2 * fromIntegral partCount)
      | otherwise = corruptBytecode "attribute key tag" tag

-- | Evaluate a hasAttr expression from bytecode.  A failure while the
-- value asked is evaluated gains the line naming it, as upstream's
-- @ExprOpHasAttr::eval@ evaluates it (eval.cc at 2.36.0); the names after
-- it are read under none.
evalBcHasAttr :: (MonadEval m) => Env -> Word32 -> m NixValue
evalBcHasAttr env bcIdx0 = do
  targetIdx <- cbcArg1 bcIdx0
  (pathLen, pathOff) <- cbcCountedPayload bcIdx0 =<< cbcArg2 bcIdx0
  targetVal <- addErrorTrace "in the argument of '?'" (evalBytecode env targetIdx)
  VBool <$> hasBcAttrPath env pathLen pathOff targetVal

-- | Resolve one attr-path element (two words at @off@) to the name it
-- selects.  A static name is the symbol the bytecode holds.  A computed
-- one is read and interned as upstream's select and has-attr read and
-- intern one ('computedAttrName').
resolveBcAttrKey :: (MonadEval m) => Env -> Word32 -> m Symbol
resolveBcAttrKey = resolveBcAttrKeyUnder id
{-# INLINE resolveBcAttrKey #-}

-- | 'resolveBcAttrKey' with a computed name read inside what a construct
-- does with a failure of the reading, the lines a select adds, say.  A
-- static name cannot fail, so nothing is set up around it.
resolveBcAttrKeyUnder :: (MonadEval m) => (m Symbol -> m Symbol) -> Env -> Word32 -> m Symbol
resolveBcAttrKeyUnder context env off = do
  keyTag <- cbcData off
  keyVal <- cbcData (off + 1)
  resolved keyTag keyVal
  where
    resolved keyTag keyVal
      | keyTag == attrkeyStatic = pure (Symbol keyVal)
      | keyTag == attrkeyDynamic = context (evalBytecode env keyVal >>= computedAttrName)
      | otherwise = corruptBytecode "attribute key tag" keyTag
{-# INLINE resolveBcAttrKeyUnder #-}

-- | A name a select's or a @?@'s path computes, read and interned as
-- upstream's @getName@ reads and interns one (eval.cc): its refusal of a
-- value that is not a string without context, null among them
-- ('internComputedName'), is under the line @forceStringNoCtx@ is given
-- there.  A string without context is not refused, so nothing is set up
-- around reading it.
computedAttrName :: (MonadEval m) => NixValue -> m Symbol
computedAttrName name = case name of
  VStr _ context | contextIsEmpty context -> internComputedName name
  _ -> addErrorTrace "while evaluating an attribute name" (internComputedName name)

-- | Presence walk for has-attr: intermediates force (the walk must reach
-- a set), but the terminal element is a membership check only - upstream
-- ``a ? b.c`` never evaluates the final attribute's value.
-- Each element's name is read before the value is checked to be a set,
-- as upstream's @ExprOpHasAttr::eval@ reads it, so a failing dynamic
-- name fails the walk even below a value that is not a set.
hasBcAttrPath :: (MonadEval m) => Env -> Int -> Word32 -> NixValue -> m Bool
hasBcAttrPath _ 0 _ _ = pure True
hasBcAttrPath env n off val = do
  key <- resolveBcAttrKey env off
  case val of
    VAttrs attrs ->
      attrSetLookupSymbol key attrs >>= \case
        Just thunk
          | n == 1 -> pure True
          | otherwise -> do
              inner <- force thunk
              hasBcAttrPath env (n - 1) (off + 2) inner
        Nothing -> pure False
    _ -> pure False

-- | Evaluate attribute set from bytecode.
evalBcAttrs :: (MonadEval m) => Env -> Word32 -> m NixValue
evalBcAttrs env bcIdx0 = do
  kind <- cbcFlags bcIdx0
  bindings <- countedPayload1 bcIdx0 >>= uncurry decodeBcBindings
  case setKind kind of
    Just PlainSet -> evalBcNonRecAttrs env bindings
    Just (RecSet values) -> cbcArg2 bcIdx0 >>= \captureOff -> withBcCaptureInfo captureOff (evalBcRecAttrs values env bindings)
    Nothing -> corruptBytecode "attribute set flag" kind

-- | What an attribute set is.
data SetKind
  = -- | A set that is not recursive.
    PlainSet
  | -- | A recursive set, its static values made as the 'FrameValues' say.
    RecSet !FrameValues

-- | The kind of attribute set an instruction's flag says it is, or
-- 'Nothing' for a flag the compiler never writes.
setKind :: Word8 -> Maybe SetKind
setKind kind
  | kind == attrsPlain = Just PlainSet
  | kind == attrsRec = Just (RecSet MaybeThunkValues)
  | kind == attrsRecOverrides = Just (RecSet ThunkValues)
  | otherwise = Nothing

-- | Evaluate a non-recursive attr set from bytecode bindings: its static
-- attributes ('bindStaticAttrs'), then its dynamic ones
-- ('bindDynamicAttrs'), whose names are evaluated in the enclosing env,
-- as upstream's @ExprAttrs::eval@ in eval.cc binds them.
--
-- Values go through 'cheapThunkBc', so a constant or a variable becomes
-- the value rather than a thunk over it, which is what upstream's
-- non-recursive @ExprAttrs::eval@ does through @maybeThunk@.  The env here
-- is the enclosing one and is fully built, so every variable's cell can
-- be read now.
evalBcNonRecAttrs :: (MonadEval m) => Env -> BcBindings -> m NixValue
evalBcNonRecAttrs env bindings =
  bindStaticAttrs cheapThunkBc env env bindings
    >>= fmap VAttrs . literalSet SetLiteral cheapThunkBc env bindings

-- | The set of bindings whose static attributes are bound, with its
-- dynamic ones bound in @dynamicEnv@ ('bindDynamicAttrs') when it has
-- any.  It is sized as upstream sizes a literal's set, for one attribute
-- per static name and one per dynamic binding (@attrs.size() +
-- dynamicAttrs.size()@ in eval.cc's @ExprAttrs::eval@), so a literal
-- whose every name is a null @${...}@ makes an empty set of its own.
literalSet :: (MonadEval m) => SetSite -> (Env -> Word32 -> m Thunk) -> Env -> BcBindings -> Map Symbol AttrEntry -> m AttrSet
literalSet site mkValueThunk dynamicEnv bindings@(BcBindings (BcBindingCounts names dynamics) _ _ _) statics =
  withDynamics >>= attrSetFromSymbolEntriesSizedFor site (names + dynamics)
  where
    withDynamics
      | dynamics == 0 = pure statics
      | otherwise = bindDynamicAttrs mkValueThunk dynamicEnv bindings statics

-- | The construct a binding frame belongs to.
data FrameKind = LetFrame | RecFrame

-- | The site of a frame's env.
frameSite :: FrameKind -> EnvSite
frameSite LetFrame = EnvLet
frameSite RecFrame = EnvRec

-- | The site of the env holding what a frame captures from outside it.
frameCaptureSite :: FrameKind -> EnvSite
frameCaptureSite LetFrame = EnvLetCapture
frameCaptureSite RecFrame = EnvRecCapture

-- | How the frame of a recursive attr set or a @let@ holds its names.
data FrameLayout
  = -- | In this many slots, one per name in declaration order: every
    -- name is static.
    PositionalFrame !Int
  | -- | In a name table: a name is dynamic, or the frame is a recursive
    -- set's that binds @__overrides@, whose overrides rebind its names.
    ScopedFrame

-- | The layout of the frame bindings make, from how its values are made
-- and the names the compiler counted in their t'BcBindingCounts': by slot
-- when no name is dynamic and the frame binds no @__overrides@, as the
-- resolver resolved the bindings' variables.
frameLayout :: FrameValues -> BcBindings -> FrameLayout
frameLayout MaybeThunkValues (BcBindings (BcBindingCounts names 0) _ _ _) = PositionalFrame names
frameLayout _ _ = ScopedFrame

-- | How a frame makes the value a static name's binding gives it.
data FrameValues
  = -- | As upstream's @maybeThunk@ makes it ('frameThunkBc'), a variable
    -- naming one of the frame's own names sharing its cell where the
    -- frame's shares say ('Nix.Eval.Compile.siblingShares').
    MaybeThunkValues
  | -- | As a thunk of its own, but for an inherited name's, as upstream
    -- makes the values of a recursive set that binds @__overrides@
    -- (@ExprAttrs::eval@ in eval.cc).
    ThunkValues

-- | The frame of a recursive attr set or a @let@ in @env@ whose names are
-- not all static, or of a recursive set that binds @__overrides@: an env
-- whose name table binds the static names
-- ('bcBindingStaticKeys'), under @env@ as @captureInfo@ trims it
-- ('buildBcCaptureEnv'), whose with-scopes the frame sees.  Answers the env
-- and the static attributes, their values made as @values@ says and
-- filled into its table before any dynamic name is evaluated in it, as
-- upstream's @ExprAttrs::eval@ in eval.cc fills @env2@ first, and an
-- action that binds names of the table to other cells.  Inlined, as
-- 'tieBindingFrame' is, so that each caller's sites are constants.
{-# INLINE scopeBindingFrame #-}
scopeBindingFrame :: (MonadEval m) => FrameKind -> FrameValues -> Env -> BcBindings -> BcCaptureInfo -> m (Env, Map Symbol AttrEntry, Map Symbol Thunk -> m ())
scopeBindingFrame kind values env bindings captureInfo = do
  names <- bcBindingStaticKeys bindings
  scope <- buildCAttrSetKeys names
  parent <- buildBcCaptureEnv (frameCaptureSite kind) env captureInfo
  frame <- newScopeEnv (frameSite kind) (Just parent) (AttrSet (flatCAttrSet scope))
  statics <- case values of
    MaybeThunkValues -> bindScopedStatics (AttrSet (flatCAttrSet scope)) frame env bindings
    ThunkValues -> bindStaticAttrs mkThunkBc frame env bindings
  fillCAttrSetValues scope (Map.map entryThunk statics)
  pure (frame, statics, fillCAttrSetValues scope)

-- | The static attributes of a frame whose names are in @table@, bound in
-- it ('bindStaticAttrs'), each value as upstream's @maybeThunk@ makes it.
-- Upstream binds a recursive set's static names by slot whether it has a
-- dynamic name or not, so a variable naming one of them, whose entry is
-- not filled yet, gets a thunk of its own ('scopedValueThunk'), and then
-- takes its sibling's cell where the frame's shares say, each share a
-- pair of symbols ('Nix.Eval.Compile.siblingShares').  A share naming a
-- symbol the frame does not bind statically, which only corrupt bytecode
-- holds, fails.
bindScopedStatics :: (MonadEval m) => AttrSet -> Env -> Env -> BcBindings -> m (Map Symbol AttrEntry)
bindScopedStatics table frame env bindings@(BcBindings _ shares _ _) =
  bindStaticAttrs (scopedValueThunk table) frame env bindings >>= \bound -> foldBcShares shareEntry bound shares
  where
    shareEntry entries name target = case (Map.lookup (Symbol name) entries, Map.lookup (Symbol target) entries) of
      (Just (AttrEntry pos _), Just (AttrEntry _ cell)) -> pure (Map.insert (Symbol name) (AttrEntry pos cell) entries)
      (Nothing, _) -> corruptBytecode "share symbol" name
      (_, Nothing) -> corruptBytecode "share symbol" target

-- | 'cheapThunkBc' for a static name's value in a frame whose names are in
-- @table@, but for a variable naming one of them: that name's entry is
-- not filled yet, so the variable gets a thunk of its own, as a variable
-- whose slot is empty does upstream.  'cheapThunkBc' would look the name
-- up now, and a lookup passes over an entry not filled yet to an
-- enclosing name table, which may bind the same name.
scopedValueThunk :: (MonadEval m) => AttrSet -> Env -> Word32 -> m Thunk
scopedValueThunk table frame valBcIdx =
  cbcOpcode valBcIdx >>= \case
    OpVar ->
      cbcArg1 valBcIdx >>= \sym ->
        attrSetMemberSymbol (Symbol sym) table >>= \case
          True -> mkThunkBc frame valBcIdx
          False -> cheapThunkBc frame valBcIdx
    _ -> cheapThunkBc frame valBcIdx

-- | The positional frame of a recursive attr set or a @let@ in @env@: the
-- frame's env and the cells in its slots, in declaration order, tied by
-- 'tieFrame' as upstream's @ExprAttrs::eval@ and @ExprLet::eval@ tie
-- @env2@, their values made as 'buildBcSlotThunks' makes them.  A
-- variable naming one of the frame's own slots then takes that slot's
-- cell where the frame's shares say, each a pair of slots
-- ('Nix.Eval.Compile.siblingShares'), and the cells answered are read
-- back from the slots; a frame with none reads no more than their count.
-- Its parent is @env@ as @captureInfo@ trims it
-- ('buildBcCaptureEnv'), whose with-scopes the frame sees, and it has the
-- slots its 'PositionalFrame' layout counts.
{-# INLINE tieBindingFrame #-}
tieBindingFrame :: (MonadEval m) => FrameKind -> Env -> BcBindings -> BcCaptureInfo -> Int -> m (Env, [Thunk])
tieBindingFrame kind env bindings@(BcBindings _ shares _ _) captureInfo slotCount = do
  parent <- buildBcCaptureEnv (frameCaptureSite kind) env captureInfo
  (frame, cells) <- tieFrame (frameSite kind) (Just parent) slotCount (\frame -> buildBcSlotThunks frame env bindings)
  case shares of
    BcShares 0 _ -> pure (frame, cells)
    _ -> do
      foldBcShares (\() slot target -> shareSlot (corruptBytecode "share slot") frame slot target) () shares
      (frame,) <$> envSlotCells frame slotCount

-- | Evaluate a recursive attr set from bytecode bindings, its static
-- values made as @values@ says.
evalBcRecAttrs :: (MonadEval m) => FrameValues -> Env -> BcBindings -> BcCaptureInfo -> m NixValue
evalBcRecAttrs values env bindings captureInfo = case frameLayout values bindings of
  PositionalFrame slotCount -> do
    -- Positional path: slots for variable lookup, CAttrSet for return.
    (_, thunkList) <- tieBindingFrame RecFrame env bindings captureInfo slotCount
    staticAttrsFromSlots bindings thunkList >>= fmap VAttrs . attrSetFromSymbolEntries SetRec
  ScopedFrame -> do
    -- Dynamic-key path, and every set that binds @__overrides@: each
    -- dynamic name and value is evaluated in a frame whose name table
    -- holds the static names, as upstream's are in env2, so a dynamic name
    -- sees its static siblings and the enclosing variables, and no other
    -- dynamic name.  The table is filled by then, so a dynamic value is made
    -- as upstream's @maybeThunk@ makes it (eval.cc's @ExprAttrs::eval@).
    -- What anything made in the frame reads is the table's entry, which an
    -- override rebinds, as upstream replaces env2's value.
    (recEnv, statics, rebind) <- scopeBindingFrame RecFrame values env bindings captureInfo
    overriddenStatics values rebind statics >>= fmap VAttrs . literalSet SetRec cheapThunkBc recEnv bindings

-- | A recursive set's static attributes once its @__overrides@ applies, as
-- upstream's @ExprAttrs::eval@ applies it (eval.cc): the attribute is
-- forced as the set is evaluated, before any dynamic name, and each
-- attribute of the set it gives either replaces the one the set binds by
-- its name, in the set and in the frame's table its siblings read
-- (@rebind@), or is
-- added, at the override's position either way.  Only a set whose values
-- are 'ThunkValues', which the compiler gives a set binding @__overrides@,
-- has one; its frame is scoped, and a sibling is a thunk of its own
-- there, so it reads the table's entry when it is forced, after this.
overriddenStatics :: (MonadEval m) => FrameValues -> (Map Symbol Thunk -> m ()) -> Map Symbol AttrEntry -> m (Map Symbol AttrEntry)
overriddenStatics MaybeThunkValues _ statics = pure statics
overriddenStatics ThunkValues rebind statics = do
  name <- symbolIntern overridesName
  case Map.lookup name statics of
    Nothing -> pure statics
    Just entry -> do
      overrides <-
        force (entryThunk entry) >>= \case
          VAttrs set -> attrSetFoldM (\acc sym override -> pure (Map.insert sym override acc)) Map.empty set
          other -> addErrorTrace "while evaluating the `__overrides` attribute" (expectedFailure "a set" other)
      rebind (Map.map entryThunk (Map.intersection overrides statics))
      pure (Map.union overrides statics)

-- | Evaluate a let expression from bytecode.
evalBcLet :: (MonadEval m) => Env -> Word32 -> m NixValue
evalBcLet env bcIdx0 = do
  bindings <- countedPayload1 bcIdx0 >>= uncurry decodeBcBindings
  bodyIdx <- cbcArg2 bcIdx0
  captureOff <- cbcArg3 bcIdx0
  withBcCaptureInfo captureOff $ \captureInfo -> case frameLayout MaybeThunkValues bindings of
    PositionalFrame slotCount -> do
      -- Positional path: slots for O(1) lookup.
      (letEnv, _) <- tieBindingFrame LetFrame env bindings captureInfo slotCount
      evalBytecode letEnv bodyIdx
    ScopedFrame -> do
      -- A dynamic key, which the parser refuses in a let as upstream's
      -- parser.y does, so only an AST built outside the parser reaches
      -- here.  Upstream's ExprLet::eval binds the static names alone and
      -- never evaluates a dynamic one (eval.cc), so neither does this.
      (letEnv, _, _) <- scopeBindingFrame LetFrame MaybeThunkValues env bindings captureInfo
      evalBytecode letEnv bodyIdx

-- | The cells of positional bytecode bindings' slots, in declaration
-- order, as upstream's @ExprAttrs::eval@ and @ExprLet::eval@ fill
-- @env2@'s (eval.cc).  A name's value is made in the frame as 'frameThunkBc'
-- makes it, a variable naming one of the frame's own slots, none of which is
-- filled yet, a thunk of its own.
-- An inherited variable is read from the enclosing env, as upstream evaluates
-- an Inherited attribute there through @maybeThunk@; that env is fully built,
-- so the variable's own cell can be shared now.
buildBcSlotThunks :: (MonadEval m) => Env -> Env -> BcBindings -> m [Thunk]
buildBcSlotThunks recEnv outerEnv bindings = reverse <$> foldBindings slotCell [] bindings
  where
    {-# INLINE slotCell #-}
    slotCell made (BcNamed _ _ valBcIdx) = (: made) <$> frameThunkBc recEnv valBcIdx
    slotCell made (BcInherit _ _ valBcIdx) = (: made) <$> cheapThunkBc outerEnv valBcIdx
    slotCell made (BcInheritFrom fromBcIdx names) = do
      -- inherit (from) x y z; becomes one thunk per name that selects
      -- from the from-expr, each in the clause's env ('inheritFromEnv').
      fromEnv <- mkThunkBc recEnv fromBcIdx >>= inheritFromEnv
      foldBcInheritedNames (\selects inherited -> (: selects) <$> inheritedSelect fromEnv inherited) made names
    -- Unreachable for compiled code: the compiler counts every dynamic
    -- name, and frameLayout makes a positional frame only when it counts
    -- none.
    slotCell made (BcDynamic {}) = pure made

-- | The env an @inherit (from)@ clause's selects run in: the from-value's
-- thunk at slot 0, one env for every name of the clause, as upstream's
-- @ExprAttrs::buildInheritFromEnv@ makes one env for a binding set's
-- from-values (eval.cc).
inheritFromEnv :: (MonadCData m) => Thunk -> m Env
inheritFromEnv fromThunk = newEnv EnvInheritFrom Nothing [fromThunk]

-- | The thunk that selects an @inherit (from)@ name: its select runs in
-- the clause's env ('inheritFromEnv').
inheritedSelect :: (MonadCData m) => Env -> BcInheritedName -> m Thunk
inheritedSelect fromEnv (BcInheritedName _ _ selectBcIdx) = mkThunkBc fromEnv selectBcIdx

-- | Positional attributes being matched with their slots' thunks.
data SlotWalk = SlotWalk !(Map Symbol AttrEntry) ![Thunk]

-- | The attributes of positional bytecode bindings, from the cells in
-- their slots: each under the symbol the bytecode holds for it and at its
-- binding's position.
staticAttrsFromSlots :: (MonadEval m) => BcBindings -> [Thunk] -> m (Map Symbol AttrEntry)
staticAttrsFromSlots bindings thunks = (\(SlotWalk attrs _) -> attrs) <$> foldBindings step (SlotWalk Map.empty thunks) bindings
  where
    {-# INLINE step #-}
    step (SlotWalk acc (t : ts)) (BcNamed pos sym _) =
      pure (SlotWalk (Map.insert (Symbol sym) (AttrEntry pos t) acc) ts)
    step (SlotWalk acc (t : ts)) (BcInherit pos sym _) =
      pure (SlotWalk (Map.insert (Symbol sym) (AttrEntry pos t) acc) ts)
    step walk (BcInheritFrom _ names) = foldBcInheritedNames insertName walk names
    -- Unreachable for compiled code: frameLayout makes a positional frame
    -- only when the compiler counts no dynamic name, and of as many slots
    -- as it counts static names, so there is a thunk for each.
    step walk _ = pure walk
    insertName (SlotWalk acc (t : ts)) (BcInheritedName pos sym _) =
      pure (SlotWalk (Map.insert (Symbol sym) (AttrEntry pos t) acc) ts)
    insertName walk _ = pure walk

-- | The attributes bindings name statically, which upstream's
-- @ExprAttrs::eval@ in eval.cc binds before any dynamic one: a static
-- key, an inherited variable and each name of an @inherit (from)@, each
-- under the symbol the bytecode holds for it and at its binding's
-- position.  A dynamic key is left to 'bindDynamicAttrs'.  A name bound
-- twice, which only an AST built outside the parser holds, keeps its last
-- definition, as the resolver keeps it.
--
-- How a named value becomes a thunk is the caller's decision: a
-- non-recursive set makes a constant's value and shares an in-scope
-- variable's cell at once ('cheapThunkBc'); a frame whose name table is
-- being filled does the same but for a variable naming one of the frame's
-- own names, whose entry is not filled yet ('scopedValueThunk'); and a
-- recursive set that binds @__overrides@ makes each a thunk of its own
-- ('mkThunkBc').  An inherited variable is read from @outerEnv@, the env
-- around the binding set, which is always built (for a non-recursive set
-- it is @thunkEnv@ itself).
bindStaticAttrs :: (MonadEval m) => (Env -> Word32 -> m Thunk) -> Env -> Env -> BcBindings -> m (Map Symbol AttrEntry)
bindStaticAttrs mkValueThunk thunkEnv outerEnv = foldBindings addBinding Map.empty
  where
    {-# INLINE addBinding #-}
    addBinding !bound (BcNamed pos sym valBcIdx) =
      bindAt bound pos sym <$> mkValueThunk thunkEnv valBcIdx
    addBinding !bound (BcDynamic {}) = pure bound
    addBinding !bound (BcInherit pos sym valBcIdx) =
      bindAt bound pos sym <$> cheapThunkBc outerEnv valBcIdx
    addBinding !bound (BcInheritFrom fromBcIdx names) = do
      -- inherit (from) name selects name from the from-expr.  One thunk
      -- of the from-expr serves every name, as upstream's
      -- ExprAttrs::buildInheritFromEnv in eval.cc makes one, so the
      -- from-expr is evaluated once however many names it gives.  Each
      -- name's select runs in the clause's env ('inheritFromEnv').
      fromEnv <- mkThunkBc thunkEnv fromBcIdx >>= inheritFromEnv
      let addInheritFrom !acc inherited@(BcInheritedName pos sym _) =
            bindAt acc pos sym <$> inheritedSelect fromEnv inherited
      foldBcInheritedNames addInheritFrom bound names
    bindAt bound pos sym thunk = Map.insert (Symbol sym) (AttrEntry pos thunk) bound

-- | Bind the dynamic attributes of bindings whose static ones are bound,
-- one at a time in source order, as upstream's @ExprAttrs::eval@ does
-- (eval.cc).  Each name is evaluated in @dynamicEnv@
-- ('resolveBcDynamicKey'), and binds nothing if it is null.  A name
-- already bound, static or dynamic, raises upstream's error, which says
-- where the name was defined, before the next name is evaluated.  Any
-- other name names the function its value's code makes, if it makes one
-- ('nameLambdaCode'), and is bound at its binding's position to its
-- value, a thunk in @dynamicEnv@ made as the caller's @mkValueThunk@
-- makes one.
bindDynamicAttrs :: (MonadEval m) => (Env -> Word32 -> m Thunk) -> Env -> BcBindings -> Map Symbol AttrEntry -> m (Map Symbol AttrEntry)
bindDynamicAttrs mkValueThunk dynamicEnv bindings statics = foldBindings bindDynamic statics bindings
  where
    {-# INLINE bindDynamic #-}
    bindDynamic !bound (BcDynamic pos keyBcIdx valBcIdx) =
      resolveBcDynamicKey dynamicEnv keyBcIdx >>= \case
        Nothing -> pure bound
        Just sym -> case Map.lookup sym bound of
          Just earlier -> do
            definedAt <- printPos (entryPos earlier)
            throwEvalError ("dynamic attribute '" <> printSymbol (symbolText sym) <> "' already defined at " <> definedAt)
          Nothing -> do
            nameLambdaCode sym valBcIdx
            (\thunk -> Map.insert sym (AttrEntry pos thunk) bound) <$> mkValueThunk dynamicEnv valBcIdx
    bindDynamic !bound _ = pure bound

-- | The name a dynamic attribute binds, its expression evaluated in
-- @env@: none for null, and any other value read as an attribute name and
-- interned ('internComputedName'), as upstream's @ExprAttrs::eval@ skips
-- a null name and reads and interns any other (eval.cc).
resolveBcDynamicKey :: (MonadEval m) => Env -> Word32 -> m (Maybe Symbol)
resolveBcDynamicKey env keyBcIdx =
  evalBytecode env keyBcIdx >>= \case
    VNull -> pure Nothing
    name -> Just <$> internComputedName name

-- | A computed attribute name, read as a string without context and
-- interned, as upstream's @getName@ and @ExprAttrs::eval@ read and intern
-- one (eval.cc).
internComputedName :: (MonadEval m) => NixValue -> m Symbol
internComputedName = attrNameOf "dynamic attribute key" >=> symbolIntern

-- | The names bindings bind statically: static keys and inherited names,
-- which 'bindStaticAttrs' binds.  They are the name table of a frame
-- whose names are not all static ('scopeBindingFrame'), in which a
-- dynamic name and value are evaluated, so they see a static sibling and
-- the enclosing variables, as upstream's see @env2@, and no dynamic name.
bcBindingStaticKeys :: (MonadEval m) => BcBindings -> m [Symbol]
bcBindingStaticKeys = foldBindings oneBinding []
  where
    {-# INLINE oneBinding #-}
    oneBinding keys (BcNamed _ sym _) = pure (Symbol sym : keys)
    oneBinding keys (BcDynamic {}) = pure keys
    oneBinding keys (BcInherit _ sym _) = pure (Symbol sym : keys)
    oneBinding keys (BcInheritFrom _ names) = foldBcInheritedNames (\acc (BcInheritedName _ sym _) -> pure (Symbol sym : acc)) keys names

-- ---------------------------------------------------------------------------
-- Variables
-- ---------------------------------------------------------------------------

-- | Evaluate a variable the resolver left to a name table ('EVar'):
-- the value 'envLookup' finds, or upstream's undefined-variable error for
-- a name no table on the parent chain binds.
evalVar :: (MonadEval m) => Env -> Symbol -> m NixValue
evalVar env name =
  envLookup name env >>= \case
    Just thunk -> force thunk
    Nothing -> throwEvalError (undefinedVariableMessage (symbolText name))

-- | Evaluate a variable only a with could supply ('EWithVar'): the name in
-- the with-scopes the env sees, innermost to outermost, or upstream's
-- undefined-variable error when none has it, as upstream's
-- @EvalState::lookupVar@ walks a @fromWith@ variable's withs (eval.cc at
-- 2.24.9).  The resolver makes an 'EWithVar' only of a name no lexical
-- binding and no global binds, so no other lookup could find it.  A
-- trimmed closure's env holds the with-scopes it was made under
-- ('BcCapturesWithScopes').
-- Supports both resolved and lazy with-scope entries ('withScopeAt').  A
-- lazy entry is forced on first lookup and replaced in place by its set
-- ('resolveWithScopeAt'), so subsequent lookups read the set directly.
evalWithVar :: (MonadEval m) => Env -> Symbol -> m NixValue
evalWithVar env name = do
  (withArr, withCount) <- envWithScopesRaw env
  evalWithVarScopes name withArr (fromIntegral withCount) 0

-- | 'evalWithVar' from the with-scope at an index of the array onward.
evalWithVarScopes :: (MonadEval m) => Symbol -> Ptr (Ptr ()) -> Int -> Int -> m NixValue
evalWithVarScopes name withArr count idx
  | idx >= count = throwEvalError (undefinedVariableMessage (symbolText name))
  | otherwise =
      withScopeAt withArr idx >>= \case
        Left scopeThunk -> do
          scopeVal <- force scopeThunk
          case scopeVal of
            VAttrs scope -> do
              resolveWithScopeAt withArr idx scope
              lookupIn scope
            _ -> throwEvalError ("'with' requires a set, got " <> typeName scopeVal)
        Right scope -> lookupIn scope
  where
    lookupIn scope =
      attrSetLookupSymbol name scope >>= \case
        Just thunk -> force thunk
        Nothing -> evalWithVarScopes name withArr count (idx + 1)

-- ---------------------------------------------------------------------------
-- Formals matching + env helpers (used by evalBcApp, applyValue, etc.)
-- ---------------------------------------------------------------------------

-- | Match a lambda's formals against an argument thunk.  A set pattern's
-- call errors name the function as its code does ('lambdaCodeName').
matchFormals :: (MonadEval m) => Env -> EvalFormals -> LambdaCode -> Thunk -> m Env
matchFormals closureEnv (EFName _) _ argThunk =
  newEnv EnvCall (Just closureEnv) [argThunk]
matchFormals closureEnv (EFSet formals allowExtra) code argThunk = do
  argVal <- force argThunk
  matchFormalSet closureEnv code formals allowExtra argVal Nothing
matchFormals closureEnv (EFNamedSet _ formals allowExtra) code argThunk = do
  argVal <- force argThunk
  matchFormalSet closureEnv code formals allowExtra argVal (Just argThunk)

-- | Match destructuring set pattern formals against an attrset value, as
-- upstream's @callFunction@ in eval.cc does: the argument must be a set, then
-- each formal the set lacks must have a default, then, with no ellipsis, the
-- set may hold nothing else.
--
-- The env is a knot: a default is evaluated in it, where it may name
-- another formal or the @-pattern, and its slots hold the defaults'
-- cells ('formalCell', 'shareFormalSlots').  'tieFrame' builds it as
-- upstream's @callFunction@ builds @env2@.
matchFormalSet :: (MonadEval m) => Env -> LambdaCode -> [EvalFormal] -> Bool -> NixValue -> Maybe Thunk -> m Env
matchFormalSet closureEnv code formals allowExtra argVal atThunk =
  case argVal of
    VAttrs attrs -> do
      slots <- formalSlots code attrs formals
      unless allowExtra (checkExtraKeys code formals (length [() | Given _ <- slots]) attrs)
      let atSlot = maybeToList atThunk
      (formalEnv, _) <-
        tieFrame
          EnvCallFormals
          (Just closureEnv)
          (length atSlot + length slots)
          (\frame -> (atSlot ++) <$> mapM (formalCell frame) slots)
      when (any sharesSlot slots) (shareFormalSlots formalEnv (length atSlot) slots)
      pure formalEnv
    _ ->
      callSiteError
        $ addErrorTrace "while evaluating the value passed for the lambda argument"
        $ expectedFailure "a set" argVal

-- | A failure of a call to a set pattern, with the line of context
-- upstream's @callFunction@ in eval.cc adds for the call.  Upstream adds
-- it to a non-set argument only when the call has a position, which every
-- call written in source has; this evaluator records no call positions
-- and adds it to every such failure.  Upstream adds it as well where
-- forcing the argument fails, which this does not do, so that a call that
-- succeeds installs no handler.  It adds it, and a @while calling@ line,
-- to a failure in the function's body only under @show-trace@, which this
-- evaluator does not have.
callSiteError :: (MonadEval m) => m a -> m a
callSiteError = addErrorTrace "from call site"

-- | With no ellipsis, a set holding an attribute that no formal names
-- fails the call, as upstream's @callFunction@ in eval.cc checks it:
-- no two formals share a name, so the set holds one exactly when fewer of
-- its attributes fill a formal than it holds, and only then is the set
-- walked for the first such in symbol order, as upstream walks its
-- @Bindings@.  The message names the function as its binding spells it
-- and the argument as a symbol prints ('printSymbol'), as upstream passes
-- the one as a string and the other as a symbol.
checkExtraKeys :: (MonadEval m) => LambdaCode -> [EvalFormal] -> Int -> AttrSet -> m ()
checkExtraKeys code formals given attrs = do
  size <- attrSetSize attrs
  when (given /= size) $
    attrSetFindName (`notElem` map efName formals) attrs >>= mapM_ unexpected
  where
    unexpected name = do
      lambdaName <- lambdaCodeName code
      callSiteError (throwEvalError ("function '" <> lambdaNameText lambdaName <> "' called with unexpected argument '" <> printSymbol (symbolText name) <> "'"))

-- | What fills a formal's slot at a call.
data FormalSlot
  = -- | The argument's attribute of the formal's name.
    Given !Thunk
  | -- | The formal's default, by its bytecode index.
    Defaulted !Word32
  | -- | The formal's default, by its bytecode index: a variable naming a
    -- slot of the call's frame whose cell the formal's slot shares
    -- ('SharedDefault').
    DefaultedShared !Word32

-- | Whether a formal's slot shares another slot's cell.
sharesSlot :: FormalSlot -> Bool
sharesSlot (DefaultedShared _) = True
sharesSlot _ = False

-- | The cell a formal's slot holds before a default naming a slot takes
-- that slot's cell ('shareFormalSlots'), as upstream's @callFunction@
-- makes it (eval.cc): the argument's attribute, or a default as
-- 'frameThunkBc' makes it in the call's frame, a variable naming a slot of
-- the frame, which is not filled yet, a thunk of its own.
formalCell :: (MonadEval m) => Env -> FormalSlot -> m Thunk
formalCell _ (Given thunk) = pure thunk
formalCell frame (Defaulted defBcIdx) = frameThunkBc frame defBcIdx
formalCell frame (DefaultedShared defBcIdx) = frameThunkBc frame defBcIdx

-- | Give each formal's slot whose default shares a slot's cell
-- ('DefaultedShared') the cell that slot holds once filled, the first
-- formal in the slot given.  The default is a variable naming the slot
-- (its code's second argument).  That slot shares a cell in turn when its
-- formal's default does and the argument leaves the formal out, so each
-- default follows the chain to the first slot that holds a cell of its
-- own, which upstream fills before every slot that shares it.  A chain
-- the compiler writes only names slots filled before its own, so it
-- follows each formal's default at most once and ends; one that goes on,
-- a cycle, or names a slot past the frame's, is corrupt bytecode.
shareFormalSlots :: (MonadEval m) => Env -> Int -> [FormalSlot] -> m ()
shareFormalSlots frame firstFormal slots =
  forM_ (zip [fromIntegral firstFormal ..] slots) $ \case
    (slot, DefaultedShared defBcIdx) ->
      cbcArg2 defBcIdx >>= ownCellSlot slots >>= \end -> case slotAt end of
        DefaultedShared _ : _ -> corruptBytecode "shared default slot" end
        _ -> shareSlot (corruptBytecode "share slot") frame slot end
    _ -> pure ()
  where
    -- The formals' slots from a slot of the frame on: none for the
    -- @-pattern's slot or for one past the frame's.
    slotAt target
      | fromIntegral target < firstFormal = []
      | otherwise = drop (fromIntegral target - firstFormal) slots
    -- The walk takes one of @unwalked@'s formals for each default it
    -- follows and stops when none is left, having followed as many
    -- defaults as there are formals, which only a cycle makes it do; it
    -- then ends on a slot whose default still shares.  It answers a slot
    -- on every path rather than failing on the cycle itself: a path that
    -- fails would keep GHC from passing and answering the slot unboxed,
    -- and box it on every call.
    ownCellSlot unwalked target = case (slotAt target, unwalked) of
      (DefaultedShared defBcIdx : _, _ : rest) -> cbcArg2 defBcIdx >>= ownCellSlot rest
      _ -> pure target

-- | What fills each formal's slot, found by the formal's symbol.  A
-- formal with neither an attribute nor a default fails the call, the
-- first such in symbol order named, as upstream sorts a set pattern's
-- formals by symbol (@validateFormals@ in parser-state.hh) and stops at
-- the first it cannot fill (@callFunction@ in eval.cc).
formalSlots :: (MonadEval m) => LambdaCode -> AttrSet -> [EvalFormal] -> m [FormalSlot]
formalSlots code attrs formals = do
  slots <- mapM formalSlot formals
  case partitionEithers slots of
    ([], found) -> pure found
    (name : names, _) -> do
      lambdaName <- lambdaCodeName code
      callSiteError (throwEvalError ("function '" <> lambdaNameText lambdaName <> "' called without required argument '" <> printSymbol (symbolText (minimum (name :| names))) <> "'"))
  where
    formalSlot (EvalFormal name def) =
      attrSetLookupSymbol name attrs >>= \case
        Just thunk -> pure (Right (Given thunk))
        Nothing -> pure $! defaultedSlot name def
    defaultedSlot name = \case
      NoDefault -> Left name
      Default defBcIdx -> Right (Defaulted defBcIdx)
      SharedDefault defBcIdx -> Right (DefaultedShared defBcIdx)

-- ---------------------------------------------------------------------------
-- Builtin definitions
-- ---------------------------------------------------------------------------

-- | How a builtin takes the argument at one position.
data ArgMode
  = -- | Forced as the builtin is applied to its last argument, before
    -- it runs, for a primop that forces it before anything it does can
    -- be observed.  A partial application holds it unforced until then,
    -- as upstream forces nothing before a primop has every argument.
    ForceOnApply
  | -- | Held as a thunk, for a primop that forces it later than that:
    -- after it checks an earlier argument, after a later argument, around
    -- a catch, or only on some paths.  The builtin forces it where
    -- upstream does.
    ForceOnUse
  deriving (Eq, Show)

-- | A builtin's shape: how it takes each argument, first to last (the
-- arity is the length), and its implementation over the arguments taken.
-- Each shape below defines both together, and its implementation type
-- marks a 'ForceOnUse' position with a 'BuiltinArg' parameter, so the
-- modes 'applyBuiltin' takes arguments by are the ones the implementation
-- matches.
data BuiltinDef m = BuiltinDef
  { bdArgs :: !(NonEmpty ArgMode),
    bdApply :: [BuiltinArg] -> m NixValue
  }

-- | The value of an argument a builtin has taken, forcing it if it was
-- held unforced.
argValue :: (MonadEval m) => BuiltinArg -> m NixValue
argValue (ArgForced val) = pure val
argValue (ArgDeferred thunk) = force thunk

-- | An argument a builtin has taken, as a thunk to share, such as the
-- function every element of @map@'s result applies.
argAsThunk :: (MonadCData m) => BuiltinArg -> m Thunk
argAsThunk (ArgForced val) = evaluated val
argAsThunk (ArgDeferred thunk) = pure thunk

-- | A set, at a site, of attributes defined nowhere in source, each holding a value
-- already computed.
valuesSet :: (MonadCData m) => SetSite -> Map Text NixValue -> m NixValue
valuesSet site values = VAttrs <$> (traverse evaluated values >>= attrSetFromMap site)

-- | A list of values already computed.
valuesList :: (MonadCData m) => [NixValue] -> m NixValue
valuesList values = mapM evaluated values >>= thunksList

-- | A list of thunks.
thunksList :: (MonadCData m) => [Thunk] -> m NixValue
thunksList thunks = VList <$> clistFromThunks (map unThunk thunks)

-- | A list's elements, as thunks.
listThunks :: (MonadCData m) => CList -> m [Thunk]
listThunks cl = map Thunk <$> clistThunks cl

-- | The failure of a builtin run with arguments that do not fit its
-- shape, which 'applyBuiltin' never builds: it runs a builtin at its last
-- position, with the argument at every 'ForceOnApply' position forced.
arityError :: (MonadEval m) => Builtin -> m a
arityError builtin = throwEvalError ("builtins." <> builtinName builtin <> ": internal arity error")

-- | One argument, forced as it is applied.
forced1 :: (MonadEval m) => (NixValue -> m NixValue) -> Builtin -> BuiltinDef m
forced1 f builtin = BuiltinDef (ForceOnApply :| []) $ \case
  [ArgForced a] -> f a
  _ -> arityError builtin

-- | Two arguments, both forced, first to last, before the builtin runs.
forced2 :: (MonadEval m) => (NixValue -> NixValue -> m NixValue) -> Builtin -> BuiltinDef m
forced2 f builtin = BuiltinDef (ForceOnApply :| [ForceOnApply]) $ \case
  [ArgForced a, ArgForced b] -> f a b
  _ -> arityError builtin

-- | One argument, held unforced.
onUse1 :: (MonadEval m) => (BuiltinArg -> m NixValue) -> Builtin -> BuiltinDef m
onUse1 f builtin = BuiltinDef (ForceOnUse :| []) $ \case
  [a] -> f a
  _ -> arityError builtin

-- | Two arguments, both held unforced.
onUse2 :: (MonadEval m) => (BuiltinArg -> BuiltinArg -> m NixValue) -> Builtin -> BuiltinDef m
onUse2 f builtin = BuiltinDef (ForceOnUse :| [ForceOnUse]) $ \case
  [a, b] -> f a b
  _ -> arityError builtin

-- | Two arguments, the first held unforced and the second forced as it
-- is applied.
onUseFirst :: (MonadEval m) => (BuiltinArg -> NixValue -> m NixValue) -> Builtin -> BuiltinDef m
onUseFirst f builtin = BuiltinDef (ForceOnUse :| [ForceOnApply]) $ \case
  [a, ArgForced b] -> f a b
  _ -> arityError builtin

-- | Two arguments, the first forced before the builtin runs and the
-- second held unforced.
onUseSecond :: (MonadEval m) => (NixValue -> BuiltinArg -> m NixValue) -> Builtin -> BuiltinDef m
onUseSecond f builtin = BuiltinDef (ForceOnApply :| [ForceOnUse]) $ \case
  [ArgForced a, b] -> f a b
  _ -> arityError builtin

-- | Three arguments, the first forced before the builtin runs and the
-- others held unforced.
onUseLastTwo :: (MonadEval m) => (NixValue -> BuiltinArg -> BuiltinArg -> m NixValue) -> Builtin -> BuiltinDef m
onUseLastTwo f builtin = BuiltinDef (ForceOnApply :| [ForceOnUse, ForceOnUse]) $ \case
  [ArgForced a, b, c] -> f a b c
  _ -> arityError builtin

-- | Every builtin's shape and implementation.  Upstream binds
-- @fetchMercurial@ and nova-nix has no implementation for it: it takes
-- one argument, forced, and fails naming itself an unknown builtin.
builtinDef :: (MonadEval m) => Builtin -> BuiltinDef m
builtinDef builtin = shape builtin
  where
    shape = case builtin of
      -- Type checking (arity 1)
      Builtin.TypeOf -> forced1 (pure . mkStr . typeOfValue)
      Builtin.IsNull -> forced1 (pure . VBool . isNullVal)
      Builtin.IsInt -> forced1 (pure . VBool . isIntVal)
      Builtin.IsFloat -> forced1 (pure . VBool . isFloatVal)
      Builtin.IsBool -> forced1 (pure . VBool . isBoolVal)
      Builtin.IsString -> forced1 (pure . VBool . isStringVal)
      Builtin.IsList -> forced1 (pure . VBool . isListVal)
      Builtin.IsAttrs -> forced1 (pure . VBool . isAttrsVal)
      Builtin.IsFunction -> forced1 (pure . VBool . isFunctionVal)
      -- List operations (arity 1)
      Builtin.Length -> forced1 builtinLength
      Builtin.Head -> forced1 builtinHead
      Builtin.Tail -> forced1 builtinTail
      -- String operations (arity 1)
      Builtin.ToString -> onUse1 (fmap (uncurry VStr) . coerceToStringPermissive . argValue)
      Builtin.StringLength -> onUse1 builtinStringLength
      -- Control (arity 1)
      Builtin.Throw -> onUse1 builtinThrow
      Builtin.Abort -> onUse1 builtinAbort
      -- Attr set operations (arity 1)
      Builtin.AttrNames -> forced1 builtinAttrNames
      Builtin.AttrValues -> forced1 builtinAttrValues
      Builtin.ListToAttrs -> forced1 builtinListToAttrs
      -- Attr set operations (arity 2)
      Builtin.HasAttr -> onUseSecond builtinHasAttr
      Builtin.GetAttr -> onUseSecond builtinGetAttr
      Builtin.RemoveAttrs -> onUseSecond builtinRemoveAttrs
      Builtin.IntersectAttrs -> onUseSecond builtinIntersectAttrs
      Builtin.CatAttrs -> onUseSecond builtinCatAttrs
      -- List higher-order (arity 2)
      Builtin.Map -> onUseFirst builtinMap
      Builtin.Filter -> onUseFirst builtinFilter
      Builtin.GenList -> onUseFirst builtinGenList
      Builtin.Sort -> onUseFirst builtinSort
      Builtin.ConcatMap -> onUseSecond builtinConcatMap
      Builtin.Any -> onUseSecond builtinAny
      Builtin.All -> onUseSecond builtinAll
      Builtin.Elem -> onUseFirst builtinElem
      Builtin.ElemAt -> onUseFirst builtinElemAt
      Builtin.Partition -> onUseSecond builtinPartition
      Builtin.GroupBy -> onUseSecond builtinGroupBy
      -- String operations (arity 2)
      Builtin.ConcatStringsSep -> onUseSecond builtinConcatStringsSep
      -- Arity 3
      Builtin.FoldlStrict -> onUseLastTwo builtinFoldl
      Builtin.Substring -> onUseLastTwo builtinSubstring
      -- Numeric
      Builtin.IsPath -> forced1 (pure . VBool . isPathVal)
      Builtin.Ceil -> forced1 builtinCeil
      Builtin.Floor -> forced1 builtinFloor
      Builtin.Seq -> forced2 builtinSeq
      Builtin.Trace -> onUse2 builtinTrace
      Builtin.Warn -> onUseSecond builtinWarn
      Builtin.UnsafeDiscardStringContext -> onUse1 builtinDiscardContext
      Builtin.UnsafeDiscardOutputDependency -> onUse1 builtinDiscardOutputDep
      Builtin.AddDrvOutputDependencies -> onUse1 builtinAddDrvOutputDeps
      -- String context introspection
      Builtin.HasContext -> forced1 builtinHasContext
      Builtin.GetContext -> forced1 builtinGetContext
      Builtin.AppendContext -> onUseSecond builtinAppendContext
      Builtin.BaseNameOf -> onUse1 builtinBaseNameOf
      Builtin.DirOf -> forced1 builtinDirOf
      Builtin.ConcatLists -> forced1 builtinConcatLists
      Builtin.LessThan -> forced2 builtinLessThan
      -- Arithmetic + bitwise
      Builtin.Add -> forced2 primAdd
      Builtin.Sub -> forced2 primSub
      Builtin.Mul -> forced2 primMul
      Builtin.Div -> forced2 primDiv
      Builtin.BitAnd -> onUseSecond (bitwise (.&.))
      Builtin.BitOr -> onUseSecond (bitwise (.|.))
      Builtin.BitXor -> onUseSecond (bitwise xor)
      -- Attr set higher-order
      Builtin.MapAttrs -> onUseFirst builtinMapAttrs
      Builtin.FunctionArgs -> forced1 builtinFunctionArgs
      Builtin.ZipAttrsWith -> onUseSecond builtinZipAttrsWith
      -- String manipulation
      Builtin.Match -> onUseSecond builtinMatch
      Builtin.Split -> onUseSecond builtinSplit
      Builtin.ReplaceStrings -> onUseLastTwo builtinReplaceStrings
      Builtin.CompareVersions -> onUseSecond builtinCompareVersions
      Builtin.SplitVersion -> forced1 builtinSplitVersion
      Builtin.ParseDrvName -> forced1 builtinParseDrvName
      -- Serialization + hashing
      Builtin.ToJSON -> onUse1 builtinToJSON
      Builtin.FromJSON -> forced1 builtinFromJSON
      Builtin.HashString -> onUseSecond builtinHashString
      -- Error handling + sequencing
      Builtin.TryEval -> onUse1 builtinTryEval
      Builtin.DeepSeq -> onUse2 builtinDeepSeq
      -- Graph traversal
      Builtin.GenericClosure -> forced1 builtinGenericClosure
      -- IO builtins (delegate to MonadEval methods)
      Builtin.Import -> forced1 builtinImport
      Builtin.ReadFile -> forced1 builtinReadFile
      Builtin.PathExists -> forced1 builtinPathExists
      Builtin.ReadDir -> forced1 builtinReadDir
      Builtin.GetEnv -> forced1 builtinGetEnv
      Builtin.ToPath -> forced1 builtinToPath
      -- Store path operations
      Builtin.Placeholder -> forced1 builtinPlaceholder
      Builtin.StorePath -> onUse1 builtinStorePath
      Builtin.FindFile -> onUseSecond builtinFindFile
      Builtin.ToFile -> onUseSecond builtinToFile
      Builtin.ScopedImport -> onUseFirst builtinScopedImport
      -- Network fetchers
      Builtin.Fetchurl -> forced1 builtinFetchurl
      Builtin.FetchTarball -> forced1 builtinFetchTarball
      Builtin.FetchGit -> forced1 builtinFetchGit
      -- Derivation construction.  The lazy 'derivation' wrapper is not a
      -- primop: it is a Nix lambda over this one, bound as a constant by
      -- "Nix.Builtins".
      Builtin.DerivationStrict -> forced1 builtinDerivationStrict
      -- Error context
      Builtin.AddErrorContext -> onUse2 builtinAddErrorContext
      -- Attr position
      Builtin.UnsafeGetAttrPos -> onUseSecond builtinUnsafeGetAttrPos
      Builtin.LineOfPos -> forced1 (builtinPositionPart PositionLine)
      Builtin.ColumnOfPos -> forced1 (builtinPositionPart PositionColumn)
      -- Debugging
      Builtin.TraceVerbose -> onUse2 builtinTraceVerbose
      Builtin.Break -> forced1 pure
      -- IO: file hashing + type detection
      Builtin.HashFile -> onUseSecond builtinHashFile
      Builtin.ReadFileType -> forced1 builtinReadFileType
      -- Serialization
      Builtin.FromTOML -> forced1 builtinFromTOML
      -- Hash conversion
      Builtin.ConvertHash -> forced1 builtinConvertHash
      -- XML serialization
      Builtin.ToXML -> onUse1 builtinToXML
      -- Source filtering + path import
      Builtin.Path -> forced1 builtinPath
      Builtin.FilterSource -> onUseFirst builtinFilterSource
      Builtin.FetchMercurial -> forced1 (const (throwEvalError ("unknown builtin '" <> builtinName builtin <> "'")))
      -- Flake references
      Builtin.ParseFlakeRef -> forced1 builtinParseFlakeRef
      Builtin.FlakeRefToString -> forced1 builtinFlakeRefToString
      Builtin.GetFlake -> forced1 (const (throwEvalError ("unknown builtin '" <> builtinName builtin <> "'")))

-- | The builtins @builtins@ lists: every one but @fetchMercurial@ and
-- @getFlake@, which nova-nix binds under upstream's names but does not
-- implement, and leaves out so that a feature test still sees them
-- missing, and the two accessors of a position's line and column, which
-- no name reaches.
listedBuiltins :: [Builtin]
listedBuiltins = filter (`notElem` [Builtin.FetchMercurial, Builtin.GetFlake, Builtin.LineOfPos, Builtin.ColumnOfPos]) [minBound .. maxBound]

-- ---------------------------------------------------------------------------
-- Builtin dispatch (partial application via accumulated args)
-- ---------------------------------------------------------------------------

-- | Apply a builtin, holding the arguments it has taken, to one more.
-- An earlier position makes the partial application, which forces
-- nothing, as upstream calls a primop only once it has every argument:
-- the caller supplies the argument as the first action gives it, a
-- thunk, or a value that no one can tell from one ('heldArgBc').  The
-- last position runs the builtin: it forces the arguments held at
-- 'ForceOnApply' positions, first to last, then takes the last as the
-- second action gives it for the builtin's mode, forced or as a thunk,
-- so a builtin forces its arguments in one order however it was applied.
-- Inlined into each application site, which measurably cuts allocation
-- on this path.
--
-- The argument is held evaluated: a value, or the cell of a thunk the
-- caller's action made as the builtin takes it, as upstream makes a call's
-- argument thunk when it makes the call.  The cell exists before this
-- runs, and the bang holds the argument as a constructor rather than as a
-- thunk that would build one.
applyBuiltin :: (MonadEval m) => Builtin -> [BuiltinArg] -> m BuiltinArg -> (ArgMode -> m BuiltinArg) -> m NixValue
applyBuiltin builtin taken takeHeld takeArg = case bdArgs definition of
  first :| later -> applyNext taken later
    where
      -- Compares how many arguments are held with how many positions
      -- follow the first: as many means the argument applied is the
      -- last and runs the builtin, fewer that it joins the partial
      -- application.
      applyNext [] [] = arguments first later taken >>= bdApply definition
      applyNext [] (_ : _) = do
        !arg <- takeHeld
        pure (VBuiltin builtin (taken ++ [arg]))
      applyNext (_ : before) (_ : remaining) = applyNext before remaining
      applyNext (_ : _) [] = arityError builtin
  where
    definition = builtinDef builtin
    -- The arguments the builtin runs with, from a position on: each one
    -- held at a 'ForceOnApply' position forced, then the last, taken by
    -- its mode.
    arguments mode _ [] = do
      !arg <- takeArg mode
      pure [arg]
    arguments mode (next : remaining) (held : rest) = do
      !arg <- forceHeld mode held
      (arg :) <$> arguments next remaining rest
    arguments _ [] (_ : _) = arityError builtin
    forceHeld ForceOnApply (ArgDeferred thunk) = ArgForced <$> force thunk
    forceHeld _ held = pure held
{-# INLINE applyBuiltin #-}

-- | Apply a function value (lambda or builtin) to one argument, in a call
-- frame of its own.  Used by higher-order builtins to invoke
-- user-supplied functions.
applyValue :: (MonadEval m) => NixValue -> NixValue -> m NixValue
applyValue fun arg = withCallFrame (applyForced fun arg)

-- | Apply the function a cell holds to one argument, in a call frame
-- that opens before the function is forced, as upstream's @callFunction@
-- forces the function it is given: how a coercion calls a @__toString@
-- and a call its @__functor@.
applyCell :: (MonadEval m) => Thunk -> NixValue -> m NixValue
applyCell funThunk arg = withCallFrame (force funThunk >>= (`applyForced` arg))

-- | 'applyValue' inside the caller's frame.
applyForced :: (MonadEval m) => NixValue -> NixValue -> m NixValue
applyForced (VLambda closureEnv formals code) arg = do
  extEnv <- evaluated arg >>= matchFormals closureEnv formals code
  evalLambdaBody extEnv code
applyForced (VBuiltin builtin taken) arg =
  applyBuiltin builtin taken (pure (ArgForced arg)) (const (pure (ArgForced arg)))
applyForced funcVal@(VAttrs attrs) arg = callFunctor funcVal attrs (`applyForced` arg)
applyForced other _ = notAFunction other

-- | Apply a function value to an UNFORCED thunk argument.  Upstream's
-- higher-order list builtins (filter, any, all, groupBy, foldl') pass
-- elements as unforced values, so an element the function never inspects
-- may contain a throw without failing the call.  A
-- builtin callee takes it as 'applyBuiltin' asks, and set-pattern
-- formals force on destructuring exactly as upstream does.
applyValueLazy :: (MonadEval m) => NixValue -> Thunk -> m NixValue
applyValueLazy fun argThunk = withCallFrame (applyUnforced fun argThunk)

-- | 'applyValueLazy' inside the caller's frame.
applyUnforced :: (MonadEval m) => NixValue -> Thunk -> m NixValue
applyUnforced (VLambda closureEnv formals code) argThunk = do
  extEnv <- matchFormals closureEnv formals code argThunk
  evalLambdaBody extEnv code
applyUnforced (VBuiltin builtin taken) argThunk = applyBuiltin builtin taken (pure (ArgDeferred argThunk)) $ \case
  ForceOnApply -> ArgForced <$> force argThunk
  ForceOnUse -> pure (ArgDeferred argThunk)
applyUnforced funcVal@(VAttrs attrs) argThunk = callFunctor funcVal attrs (`applyUnforced` argThunk)
applyUnforced other _ = notAFunction other

-- | Call a set with @__functor@, given how to apply what the functor gives
-- to the argument.  Upstream applies the functor to the set and to the
-- argument in one nested call, so both bodies run a frame below the
-- caller's, and it forces the functor inside that call (@callFunction@ in
-- eval.cc at 2.36.0): 'applyCell' opens that frame for the self
-- application and forces the functor in it, and the frame opened here
-- holds the application to the argument.  A set without @__functor@ is
-- not a function.
callFunctor :: (MonadEval m) => NixValue -> AttrSet -> (NixValue -> m NixValue) -> m NixValue
callFunctor funcVal attrs applyPartial =
  attrSetLookup "__functor" attrs >>= \case
    Just functorThunk -> do
      partiallyApplied <- applyCell functorThunk funcVal
      withCallFrame (applyPartial partiallyApplied)
    Nothing -> notAFunction funcVal

-- | Apply a function value to an argument a builtin has taken: forced,
-- or as the thunk it was held as.
applyArg :: (MonadEval m) => NixValue -> BuiltinArg -> m NixValue
applyArg fun (ArgForced val) = applyValue fun val
applyArg fun (ArgDeferred thunk) = applyValueLazy fun thunk

-- ---------------------------------------------------------------------------
-- Builtin implementations - type checking
-- ---------------------------------------------------------------------------

isNullVal :: NixValue -> Bool
isNullVal VNull = True
isNullVal _ = False

isIntVal :: NixValue -> Bool
isIntVal (VInt _) = True
isIntVal _ = False

isFloatVal :: NixValue -> Bool
isFloatVal (VFloat _) = True
isFloatVal _ = False

isBoolVal :: NixValue -> Bool
isBoolVal (VBool _) = True
isBoolVal _ = False

isStringVal :: NixValue -> Bool
isStringVal (VStr _ _) = True
isStringVal _ = False

isListVal :: NixValue -> Bool
isListVal (VList _) = True
isListVal _ = False

isAttrsVal :: NixValue -> Bool
isAttrsVal (VAttrs _) = True
isAttrsVal _ = False

isFunctionVal :: NixValue -> Bool
isFunctionVal (VLambda {}) = True
isFunctionVal (VBuiltin _ _) = True
isFunctionVal _ = False

-- ---------------------------------------------------------------------------
-- Builtin implementations - list (arity 1)
-- ---------------------------------------------------------------------------

builtinLength :: (MonadEval m) => NixValue -> m NixValue
builtinLength (VList cl) = VInt . fromIntegral <$> clistLen cl
builtinLength other = expectedFailure "a list" other

-- | An empty list is refused as upstream's @prim_head@ refuses it from
-- 2.26.0 (primops.cc).
builtinHead :: (MonadEval m) => NixValue -> m NixValue
builtinHead (VList cl) =
  clistIndex cl 0 >>= maybe (throwEvalError "'builtins.head' called on an empty list") (force . Thunk)
builtinHead other = expectedFailure "a list" other

-- | The result shares the argument's C array where upstream's
-- @prim_tail@ copies the elements after the first: a copy costs time and
-- arena memory in the list's length on every call, and sharing cannot be
-- observed because a list is never written after construction.  An empty
-- list is refused as upstream refuses it from 2.26.0.
builtinTail :: (MonadEval m) => NixValue -> m NixValue
builtinTail (VList cl) = do
  len <- clistLen cl
  if len == 0
    then throwEvalError "'builtins.tail' called on an empty list"
    else VList <$> clistDrop 1 cl
builtinTail other = expectedFailure "a list" other

-- | The element at an index, failing as upstream's @prim_elemAt@ fails
-- from 2.26.0 (primops.cc), naming the index and the list's size.  The
-- whole index is checked, as 2.30.0 and later check it.
listElemAt :: (MonadEval m) => CList -> Int64 -> m NixValue
listElemAt cl idx =
  clistIndex cl (fromIntegral idx) >>= maybe outOfBounds (force . Thunk)
  where
    outOfBounds = do
      size <- clistLen cl
      throwEvalError ("'builtins.elemAt' called with index " <> T.pack (show idx) <> " on a list of size " <> T.pack (show size))

-- ---------------------------------------------------------------------------
-- Builtin implementations - string (arity 1)
-- ---------------------------------------------------------------------------

-- | Byte length, as upstream: stringLength of a 2-byte character is 2, not 1.
builtinStringLength :: (MonadEval m) => BuiltinArg -> m NixValue
builtinStringLength arg = VInt . fromIntegral . BS.length . fst <$> coerceToStringInterp (argValue arg)

-- ---------------------------------------------------------------------------
-- Builtin implementations - control
-- ---------------------------------------------------------------------------

-- | @throw@ and @abort@ coerce their message as string interpolation
-- does, as upstream's coerce theirs: a path, or a set with @__toString@
-- or @outPath@, is a message too, and anything else fails to coerce.
-- The error channel is Text and display-only (tryEval discards the
-- message), so the messages decode lossily.
builtinThrow :: (MonadEval m) => BuiltinArg -> m NixValue
builtinThrow arg = do
  (msg, _) <- coerceToStringInterp (argValue arg)
  throwCatchableError (bytesToTextLossy msg)

-- | Upstream's @prim_abort@ in primops.cc words the message it was
-- given.
builtinAbort :: (MonadEval m) => BuiltinArg -> m NixValue
builtinAbort arg = do
  (msg, _) <- coerceToStringInterp (argValue arg)
  abortEvaluation ("evaluation aborted with the following error message: '" <> bytesToTextLossy msg <> "'")

-- | @builtins.addErrorContext message value@: the value, forced, and when
-- forcing it fails, the failure with the message as a line of its trace.
-- Upstream's @prim_addErrorContext@ (primops.cc at 2.36.0) forces the value
-- inside a @catch@ and coerces the message only there, so both are taken
-- unforced: a message is never forced when the value evaluates.  A message
-- that fails to coerce leaves the value's failure to escape, a throw still
-- catchable by @builtins.tryEval@, with a line naming the message's own
-- failure; 2.35.4 and earlier let it escape in place of the value's.  The
-- message coerces as a string, a path or a set with @__toString@ or
-- @outPath@, with no store copy (@coerceMore@ and @copyToStore@ false).
builtinAddErrorContext :: (MonadEval m) => BuiltinArg -> BuiltinArg -> m NixValue
builtinAddErrorContext message value = addEvaluatedTrace failedLine contextLine (argValue value)
  where
    contextLine = do
      (bytes, _) <- coerceToString CoerceBasic force applyCell coercePathVerbatim (argValue message)
      pure $! bytesToTextLossy bytes
    failedLine reason = "while evaluating the error message passed to builtins.addErrorContext, another error occurred: " <> reason

-- ---------------------------------------------------------------------------
-- Builtin implementations - attr set (arity 1)
-- ---------------------------------------------------------------------------

builtinAttrNames :: (MonadEval m) => NixValue -> m NixValue
builtinAttrNames (VAttrs attrs) =
  -- Nix returns attribute names lexicographically sorted; a set walks in
  -- interned-symbol order, so sort here (consistent with builtins.attrValues,
  -- which sorts via attrSetElems).
  attrSetKeys attrs >>= valuesList . map mkStr . sort
builtinAttrNames other =
  expectedFailure "a set" other

builtinAttrValues :: (MonadEval m) => NixValue -> m NixValue
builtinAttrValues (VAttrs attrs) = attrSetElems attrs >>= thunksList
builtinAttrValues other =
  expectedFailure "a set" other

-- | Upstream's @prim_listToAttrs@ (primops.cc at 2.30.0 and later): every
-- element's name is read first to last, then the first element with each
-- name has its @value@ read, in the order of the names' symbols, so a
-- later element with the same name is read only as far as its name, and a
-- missing @value@ is found in symbol order once every name is read.  Each
-- failure carries the line of context upstream gives it.
builtinListToAttrs :: (MonadEval m) => NixValue -> m NixValue
builtinListToAttrs (VList cl) = do
  named <- listThunks cl >>= mapM listToAttrsName
  let firsts = Map.fromListWith (\_ earlier -> earlier) named
  Map.traverseWithKey (const listToAttrsValue) firsts >>= fmap VAttrs . attrSetFromSymbolEntries SetListToAttrs
builtinListToAttrs other =
  addErrorTrace "while evaluating the argument passed to builtins.listToAttrs" (expectedFailure "a list" other)

-- | One element of @listToAttrs@'s list, forced to a set, with its @name@
-- read and interned before the next element is read, as upstream interns
-- it (@prim_listToAttrs@ in primops.cc), so names new to the symbol table
-- take their place in list order.
listToAttrsName :: (MonadEval m) => Thunk -> m (Symbol, AttrSet)
listToAttrsName thunk = do
  attrs <-
    force thunk >>= \case
      VAttrs attrs -> pure attrs
      other -> addErrorTrace "while evaluating an element of the list passed to builtins.listToAttrs" (expectedFailure "a set" other)
  nameThunk <- attrSetLookup "name" attrs >>= maybe (missingPairAttr "name") pure
  name <-
    addErrorTrace "while evaluating the `name` attribute of an element of the list passed to builtins.listToAttrs" $
      force nameThunk >>= attrNameOf "builtins.listToAttrs: attribute name"
  sym <- symbolIntern name
  pure (sym, attrs)

-- | The attribute an element gives: its @value@, unforced, at that
-- attribute's position, as upstream inserts it.
listToAttrsValue :: (MonadEval m) => AttrSet -> m AttrEntry
listToAttrsValue attrs = attrSetLookupEntry "value" attrs >>= maybe (missingPairAttr "value") pure

-- | A @listToAttrs@ element without the attribute, refused under the line
-- upstream's @prim_listToAttrs@ gives @EvalState::getAttr@ for it.
missingPairAttr :: (MonadEval m) => Text -> m a
missingPairAttr = missingAttr "in a {name=...; value=...;} pair"

-- ---------------------------------------------------------------------------
-- Builtin implementations - attr set (arity 2)
-- ---------------------------------------------------------------------------

-- | Upstream's @prim_hasAttr@ (primops.cc): the name, read as an attribute
-- name, then the set.
builtinHasAttr :: (MonadEval m) => NixValue -> BuiltinArg -> m NixValue
builtinHasAttr nameVal setArg = do
  name <- attrNameOf "builtins.hasAttr" nameVal
  argValue setArg >>= \case
    VAttrs attrs -> VBool <$> attrSetMember name attrs
    other -> expectedFailure "a set" other

-- | Upstream's @prim_getAttr@ (primops.cc): the name, read as an attribute
-- name, then the set.  A missing name is refused as upstream's
-- @EvalState::getAttr@ refuses it ('missingAttr').
builtinGetAttr :: (MonadEval m) => NixValue -> BuiltinArg -> m NixValue
builtinGetAttr nameVal setArg = do
  name <- attrNameOf "builtins.getAttr" nameVal
  argValue setArg >>= \case
    VAttrs attrs ->
      attrSetLookup name attrs >>= \case
        Just thunk -> force thunk
        Nothing -> missingAttr "in the attribute set under consideration" name
    other -> expectedFailure "a set" other

-- | Upstream's refusal of an attribute a set lacks where a builtin reads
-- one it requires through @EvalState::getAttr@ (eval.cc at 2.36.0): the
-- message ('missingAttrMessage') under the line of context the builtin
-- names.
missingAttr :: (MonadEval m) => Text -> Text -> m a
missingAttr context name = addErrorTrace context (throwEvalError (missingAttrMessage name))

-- | Upstream's message for an attribute a set lacks, @EvalState::getAttr@'s
-- and a select's (@ExprSelect::eval@ in eval.cc), the name printed as a
-- symbol prints ('printSymbol'): quoted where it is no identifier.
missingAttrMessage :: Text -> Text
missingAttrMessage name = "attribute '" <> printSymbol name <> "' missing"

-- | Where an attribute was defined, as upstream's @prim_unsafeGetAttrPos@
-- gives it (primops.cc at 2.24.9): its 'positionValue', and null for a
-- missing attribute.  The name is read as upstream's @forceStringNoCtx@
-- reads it, and checked before the set is forced.
builtinUnsafeGetAttrPos :: (MonadEval m) => NixValue -> BuiltinArg -> m NixValue
builtinUnsafeGetAttrPos nameVal setArg = do
  nameBytes <- structuredStringValue RefuseContext nameVal
  setVal <- argValue setArg
  attrs <- case setVal of
    VAttrs attrs -> pure attrs
    other -> expectedFailure "a set" other
  name <- decodedText "builtins.unsafeGetAttrPos" nameBytes
  attrSetLookupEntry name attrs >>= maybe (pure VNull) (positionValue . entryPos)

-- | The value of a position, as upstream's @EvalState::mkPos@ makes it
-- (eval.cc at 2.24.9): @{ column; file; line; }@ for one in a file, the
-- file a string, and null for one in text with no file behind it and for
-- 'Nix.Eval.SourcePos.noPos', the position of what no source defines.  The
-- set's own attributes are at 'Nix.Eval.SourcePos.noPos', as @mkPos@
-- allocates them with none.  The line and the column are deferred, as
-- upstream defers them: each is an application of an accessor
-- ('Builtin.LineOfPos', 'Builtin.ColumnOfPos') to the position's index,
-- which one cell holds for both, so they cost nothing until something
-- forces them, and a writer that forces nothing meets an application.
positionValue :: (MonadCData m) => PosIdx -> m NixValue
positionValue idx =
  lookupPos idx >>= \case
    Just (PosInFile file _ _) -> do
      indexCell <- evaluated (VInt (fromIntegral (unPosIdx idx)))
      line <- deferApply (VBuiltin Builtin.LineOfPos []) indexCell
      column <- deferApply (VBuiltin Builtin.ColumnOfPos []) indexCell
      fileCell <- evaluated (mkStr file)
      VAttrs <$> attrSetFromMap SetPosition (Map.fromList [("column", column), ("file", fileCell), ("line", line)])
    Just (PosInText _ _) -> pure VNull
    Just (PosInStdin _ _) -> pure VNull
    Nothing -> pure VNull

-- | The part of a position an accessor reads.
data PositionPart
  = PositionLine
  | PositionColumn

-- | An accessor of a deferred position ('positionValue'): the line or the
-- column of the position whose index it is applied to.  Nothing a program
-- writes reaches one, so the index is always one 'positionValue' recorded.
builtinPositionPart :: (MonadEval m) => PositionPart -> NixValue -> m NixValue
builtinPositionPart part indexValue = case indexValue of
  VInt n | Just word <- toIntegralSized n -> lookupPos (PosIdx word) >>= maybe notAnIndex (pure . VInt . fromIntegral . partOf)
  _ -> notAnIndex
  where
    notAnIndex = expectedFailure "the index of a recorded position" indexValue
    partOf recorded = case (part, recorded) of
      (PositionLine, PosInFile _ line _) -> line
      (PositionLine, PosInText line _) -> line
      (PositionLine, PosInStdin line _) -> line
      (PositionColumn, PosInFile _ _ column) -> column
      (PositionColumn, PosInText _ column) -> column
      (PositionColumn, PosInStdin _ column) -> column

-- | The set, checked before the list is forced, then each name read as an
-- attribute name, first to last, as upstream Nix reads them.
builtinRemoveAttrs :: (MonadEval m) => NixValue -> BuiltinArg -> m NixValue
builtinRemoveAttrs (VAttrs attrs) namesArg =
  argValue namesArg >>= \case
    VList cl -> do
      keys <- listThunks cl >>= mapM (force >=> attrNameOf "builtins.removeAttrs")
      VAttrs <$> attrSetRemoveKeys SetRemoveAttrs keys attrs
    other -> expectedFailure "a list" other
builtinRemoveAttrs other _ = expectedFailure "a set" other

-- | Upstream's @prim_intersectAttrs@ (primops.cc): it walks the smaller
-- set, the second when the two are one size, and finds each name it meets
-- in the other.  Each attribute it keeps is the second set's, position
-- included.  The result is sized for the smaller set, so two sets with
-- attributes and no name in common make an empty set of their own.  The
-- first is checked before the second is forced.
builtinIntersectAttrs :: (MonadEval m) => NixValue -> BuiltinArg -> m NixValue
builtinIntersectAttrs (VAttrs left) rightArg =
  argValue rightArg >>= \case
    VAttrs right -> intersectSets left right
    other -> expectedFailure "a set" other
builtinIntersectAttrs other _ = expectedFailure "a set" other

-- | The attributes of the second set whose names the first has.
intersectSets :: (MonadEval m) => AttrSet -> AttrSet -> m NixValue
intersectSets left right = do
  sizeLeft <- attrSetSize left
  sizeRight <- attrSetSize right
  let shared
        | sizeLeft < sizeRight = attrSetFoldM keepFoundInRight Map.empty left
        | otherwise = attrSetFoldM keepIfInLeft Map.empty right
  shared >>= fmap VAttrs . attrSetFromSymbolEntriesSizedFor SetIntersectAttrs (min sizeLeft sizeRight)
  where
    keepFoundInRight kept name _ = maybe kept (\entry -> Map.insert name entry kept) <$> attrSetLookupSymbolEntry name right
    keepIfInLeft kept name entry = maybe kept (const (Map.insert name entry kept)) <$> attrSetLookupSymbol name left

-- | Upstream's @prim_catAttrs@ (primops.cc): the name, read as an attribute
-- name and interned before the list is forced, whatever the list holds,
-- then the list.
builtinCatAttrs :: (MonadEval m) => NixValue -> BuiltinArg -> m NixValue
builtinCatAttrs nameVal listArg = do
  name <- attrNameOf "builtins.catAttrs" nameVal >>= symbolIntern
  argValue listArg >>= \case
    VList cl -> listThunks cl >>= catAttrsCollect name >>= thunksList
    other -> expectedFailure "a list" other

-- | Collect values for a given key from a list of attrsets.
-- Tail-recursive with accumulator to avoid stack overflow on large lists.
catAttrsCollect :: (MonadEval m) => Symbol -> [Thunk] -> m [Thunk]
catAttrsCollect key = go []
  where
    go !acc [] = pure (reverse acc)
    go !acc (thunk : rest) = do
      val <- force thunk
      case val of
        VAttrs attrs ->
          attrSetLookupSymbol key attrs >>= \case
            Just found -> go (found : acc) rest
            Nothing -> go acc rest
        other -> expectedFailure "a set" other

-- ---------------------------------------------------------------------------
-- Builtin implementations - list higher-order (arity 2)
-- ---------------------------------------------------------------------------

-- | Force a builtin's function argument and check it as 'expectFunction'
-- does.
forceFunctionArg :: (MonadEval m) => BuiltinArg -> m NixValue
forceFunctionArg = argValue >=> expectFunction

-- | Upstream's @forceFunction@ on a forced value (eval.cc): a lambda, a
-- builtin, or a set with @__functor@, and a failure for anything else.
expectFunction :: (MonadEval m) => NixValue -> m NixValue
expectFunction val = case val of
  VLambda {} -> pure val
  VBuiltin _ _ -> pure val
  VAttrs attrs -> do
    isFunctor <- attrSetMember "__functor" attrs
    if isFunctor then pure val else expectedFailure "a function" val
  other -> expectedFailure "a function" other

-- | @prim_map@ forces the list, returns an empty one as it is, and only
-- then forces the function (primops.cc at 2.24.9), so
-- @map (throw "a") [ ]@ is @[ ]@.  Each element is a deferred
-- application, forced only on demand.
builtinMap :: (MonadEval m) => BuiltinArg -> NixValue -> m NixValue
builtinMap funcArg (VList cl) = do
  len <- clistLen cl
  if len == 0
    then pure (VList cl)
    else do
      _ <- forceFunctionArg funcArg
      fnThunk <- argAsThunk funcArg
      listThunks cl >>= mapM (mkApplyThunk fnThunk) >>= thunksList
builtinMap _ other =
  expectedFailure "a list" other

-- | @prim_filter@, like @prim_map@, forces its function only once the
-- list is known not to be empty (primops.cc at 2.24.9).
builtinFilter :: (MonadEval m) => BuiltinArg -> NixValue -> m NixValue
builtinFilter predArg (VList cl) = do
  len <- clistLen cl
  if len == 0
    then pure (VList cl)
    else do
      predFn <- forceFunctionArg predArg
      listThunks cl >>= filterThunks predFn >>= thunksList
builtinFilter _ other =
  expectedFailure "a list" other

filterThunks :: (MonadEval m) => NixValue -> [Thunk] -> m [Thunk]
filterThunks _ [] = pure []
filterThunks predFn (thunk : rest) = do
  result <- applyValueLazy predFn thunk
  case result of
    VBool True -> (thunk :) <$> filterThunks predFn rest
    VBool False -> filterThunks predFn rest
    other -> expectedFailure "a Boolean" other

-- | @prim_genList@ forces the length, then the function, even for a
-- length of zero (primops.cc), and refuses a negative length with its
-- message.
builtinGenList :: (MonadEval m) => BuiltinArg -> NixValue -> m NixValue
builtinGenList funcArg (VInt n)
  | n < 0 = throwEvalError ("cannot create list of size " <> T.pack (show n))
  | otherwise = do
      _ <- forceFunctionArg funcArg
      -- Lazy: each element is a deferred @f i@, forced only on demand.
      -- The index is an argument value, as upstream's @prim_genList@
      -- allocates an int and an app per element.
      fnThunk <- argAsThunk funcArg
      mapM (evaluated . VInt >=> mkApplyThunk fnThunk) [0 .. n - 1] >>= thunksList
builtinGenList _ other = expectedFailure "an integer" other

-- | @prim_sort@ forces the list, returns an empty one as it is, and forces
-- the comparator before the elements (primops.cc at 2.24.9).
builtinSort :: (MonadEval m) => BuiltinArg -> NixValue -> m NixValue
builtinSort cmpArg (VList cl) = do
  len <- clistLen cl
  if len == 0
    then pure (VList cl)
    else do
      comparator <- forceFunctionArg cmpArg
      vals <- listThunks cl >>= mapM force
      mergeSort (sortComparison comparator) vals >>= valuesList
builtinSort _ other =
  expectedFailure "a list" other

-- | The comparison a sort runs between two elements.  A bare
-- @builtins.lessThan@ compares directly, as upstream's @prim_sort@
-- bypasses @callFunction@ for it (primops.cc at 2.24.9) and so opens no
-- call frame; any other comparator is applied as a function, one frame
-- per application.
sortComparison :: (MonadEval m) => NixValue -> NixValue -> NixValue -> m NixValue
sortComparison (VBuiltin Builtin.LessThan []) a b = builtinLessThan a b
sortComparison cmp a b = applyValue cmp a >>= (`applyValue` b)

-- | Stable O(n log n) merge sort under a comparison answering whether its
-- first argument is strictly less than its second.
mergeSort :: (MonadEval m) => (NixValue -> NixValue -> m NixValue) -> [NixValue] -> m [NixValue]
mergeSort _ [] = pure []
mergeSort _ [x] = pure [x]
mergeSort isLess xs = do
  let half = length xs `div` 2
      (left, right) = splitAt half xs
  sortedLeft <- mergeSort isLess left
  sortedRight <- mergeSort isLess right
  mergeSorted isLess sortedLeft sortedRight

mergeSorted :: (MonadEval m) => (NixValue -> NixValue -> m NixValue) -> [NixValue] -> [NixValue] -> m [NixValue]
mergeSorted _ [] ys = pure ys
mergeSorted _ xs [] = pure xs
mergeSorted isLess (x : xs) (y : ys) = do
  -- Stable merge: take the right element only when it is STRICTLY less than the
  -- left (@isLess y x@).  On a tie - neither strictly less - take the left
  -- element, so comparator-equal elements keep their input order, matching C++
  -- Nix's std::stable_sort.  (Comparing @isLess x y@ instead would emit @y@ on
  -- a tie and reverse equal runs.)
  result <- isLess y x
  case result of
    VBool True -> (y :) <$> mergeSorted isLess (x : xs) ys
    VBool False -> (x :) <$> mergeSorted isLess xs (y : ys)
    other -> expectedFailure "a Boolean" other

-- | Call the function on each element in turn, each in a call frame of
-- its own, as @prim_concatMap@ does (primops.cc at 2.24.9), and join the
-- lists the calls return, whose elements stay as they are.  Each result
-- is checked to be a list as its call returns, before the next call, so
-- a result that is not one fails ahead of a later element's failure.
-- The function is checked before the list is forced, and applied to
-- each element unforced, as upstream Nix applies it.
builtinConcatMap :: (MonadEval m) => NixValue -> BuiltinArg -> m NixValue
builtinConcatMap funcVal listArg = do
  func <- expectFunction funcVal
  argValue listArg >>= \case
    VList cl -> do
      thunks <- listThunks cl
      lists <- mapM (\element -> withCallFrame (callCell element func) >>= returnedList) thunks
      thunksList (concat lists)
    other -> expectedFailure "a list" other
  where
    returnedList (VList cl) = listThunks cl
    returnedList other =
      addErrorTrace "while evaluating the return value of the function passed to builtins.concatMap" (expectedFailure "a list" other)

-- | @any@ and @all@ check the function, then force the list, and apply
-- the function to each element unforced.
builtinAny :: (MonadEval m) => NixValue -> BuiltinArg -> m NixValue
builtinAny predVal listArg = do
  predFn <- expectFunction predVal
  argValue listArg >>= \case
    VList cl -> VBool <$> (listThunks cl >>= anyThunk predFn)
    other -> expectedFailure "a list" other

anyThunk :: (MonadEval m) => NixValue -> [Thunk] -> m Bool
anyThunk _ [] = pure False
anyThunk predFn (thunk : rest) = do
  result <- applyValueLazy predFn thunk
  case result of
    VBool True -> pure True
    VBool False -> anyThunk predFn rest
    other -> expectedFailure "a Boolean" other

builtinAll :: (MonadEval m) => NixValue -> BuiltinArg -> m NixValue
builtinAll predVal listArg = do
  predFn <- expectFunction predVal
  argValue listArg >>= \case
    VList cl -> VBool <$> (listThunks cl >>= allThunk predFn)
    other -> expectedFailure "a list" other

allThunk :: (MonadEval m) => NixValue -> [Thunk] -> m Bool
allThunk _ [] = pure True
allThunk predFn (thunk : rest) = do
  result <- applyValueLazy predFn thunk
  case result of
    VBool True -> allThunk predFn rest
    VBool False -> pure False
    other -> expectedFailure "a Boolean" other

-- | @prim_elem@ forces the list, then compares the needle with each
-- element through @eqValues@ (primops.cc and eval.cc at 2.36.0), which
-- forces the needle before the element inside the frame it takes, so an
-- empty list never forces the needle, and a needle that is an element's
-- own cell is that element whatever it holds.
builtinElem :: (MonadEval m) => BuiltinArg -> NixValue -> m NixValue
builtinElem needleArg (VList cl) = do
  thunks <- listThunks cl
  needle <- argAsThunk needleArg
  VBool <$> anyElement needle thunks
  where
    anyElement _ [] = pure False
    anyElement needle (thunk : rest) = do
      equal <- thunkPairEqual force (needle, thunk)
      if equal then pure True else anyElement needle rest
builtinElem _ other =
  expectedFailure "a list" other

-- | The index is forced and checked before the list: @prim_elemAt@ forces
-- it with @forceInt@ before its @elemAt@ forces the list (primops.cc at
-- 2.24.9).
builtinElemAt :: (MonadEval m) => BuiltinArg -> NixValue -> m NixValue
builtinElemAt listArg (VInt idx) = do
  list <- argValue listArg
  case list of
    VList cl -> listElemAt cl idx
    other -> expectedFailure "a list" other
builtinElemAt _ other =
  expectedFailure "an integer" other

-- | The function is checked before the list is forced, as upstream Nix
-- checks it.
builtinPartition :: (MonadEval m) => NixValue -> BuiltinArg -> m NixValue
builtinPartition predVal listArg = do
  predFn <- expectFunction predVal
  argValue listArg >>= \case
    VList cl -> do
      (rightThunks, wrongThunks) <- listThunks cl >>= partitionThunks predFn
      right <- thunksList rightThunks
      wrong <- thunksList wrongThunks
      valuesSet SetPartition (Map.fromList [("right", right), ("wrong", wrong)])
    other -> expectedFailure "a list" other

-- | Each element, forced before the function is applied to it, as
-- upstream forces each one, in the side the function puts it on.
-- Tail-recursive with accumulators to avoid stack overflow.
partitionThunks :: (MonadEval m) => NixValue -> [Thunk] -> m ([Thunk], [Thunk])
partitionThunks predFn = go [] []
  where
    go !rs !ws [] = pure (reverse rs, reverse ws)
    go !rs !ws (thunk : rest) = do
      _ <- force thunk
      result <- applyValueLazy predFn thunk
      case result of
        VBool True -> go (thunk : rs) ws rest
        VBool False -> go rs (thunk : ws) rest
        other -> expectedFailure "a Boolean" other

-- | Upstream's @prim_groupBy@ (primops.cc): each element joins the group its
-- function names, and each group holds its elements in list order.
builtinGroupBy :: (MonadEval m) => NixValue -> BuiltinArg -> m NixValue
builtinGroupBy funcVal listArg = do
  func <- expectFunction funcVal
  argValue listArg >>= \case
    VList cl -> do
      thunks <- listThunks cl
      groups <- groupByCollect func thunks Map.empty
      traverse (thunksList . reverse >=> evaluated) groups >>= fmap VAttrs . attrSetFromSymbols SetGroupBy
    other -> expectedFailure "a list" other

-- | The groups, each holding its elements last first.  A group's name is
-- interned before the function is called on the next element, as upstream
-- interns it (@prim_groupBy@ in primops.cc), so names new to the symbol
-- table take their place in list order.
groupByCollect ::
  (MonadEval m) =>
  NixValue ->
  [Thunk] ->
  Map Symbol [Thunk] ->
  m (Map Symbol [Thunk])
groupByCollect _ [] acc = pure acc
groupByCollect func (thunk : rest) !acc = do
  name <- applyValueLazy func thunk >>= attrNameOf "builtins.groupBy"
  sym <- symbolIntern name
  groupByCollect func rest (Map.insertWith (++) sym [thunk] acc)

-- ---------------------------------------------------------------------------
-- Builtin implementations - string (arity 2)
-- ---------------------------------------------------------------------------

builtinConcatStringsSep :: (MonadEval m) => NixValue -> BuiltinArg -> m NixValue
builtinConcatStringsSep (VStr sep sepCtx) listArg =
  argValue listArg >>= \case
    VList cl -> do
      pairs <- listThunks cl >>= mapM forceToStrCtx
      let texts = map fst pairs
          mergedCtx = sepCtx <> mconcat (map snd pairs)
      pure (VStr (BS.intercalate sep texts) mergedCtx)
    other -> expectedFailure "a list" other
  where
    -- Nix 2.24's coerceToString defaults copyToStore=true and
    -- concatStringsSep passes no override, so a path element is copied into
    -- the store and the result carries its SCPlain context.  Non-string
    -- scalars still error (coerceMore=False), matching interpolation.
    forceToStrCtx thunk = coerceToStringInterp (force thunk)
builtinConcatStringsSep other _ = expectedFailure "a string" other

-- ---------------------------------------------------------------------------
-- Builtin implementations - arity 3
-- ---------------------------------------------------------------------------

-- | The function is checked before the list is forced, and the initial
-- accumulator reaches the first call of the operator unforced and is
-- forced here only when the list is empty, as upstream Nix forces it, so
-- it is taken unforced.
builtinFoldl :: (MonadEval m) => NixValue -> BuiltinArg -> BuiltinArg -> m NixValue
builtinFoldl opVal initial listArg = do
  op <- expectFunction opVal
  argValue listArg >>= \case
    VList cl -> listThunks cl >>= foldlStrict op initial
    other -> expectedFailure "a list" other

-- | Strict left fold: apply @op acc elem@ for each element.  Each step's
-- result is forced (upstream foldl' strictness), the initial accumulator
-- reaches the first step as it was taken, and the element is passed as an
-- unforced thunk, as upstream does.
foldlStrict :: (MonadEval m) => NixValue -> BuiltinArg -> [Thunk] -> m NixValue
foldlStrict _ acc [] = argValue acc
foldlStrict op acc (thunk : rest) = do
  partial <- applyArg op acc
  stepped <- applyValueLazy partial thunk
  foldlStrict op (ArgForced stepped) rest

-- | Byte-indexed slicing, as upstream: offsets and lengths count bytes,
-- and a slice may fall mid-codepoint (the resulting bytes are the value).
--
-- The start is checked before the length is forced, and the length
-- before the string, as upstream checks each.  A length of zero forces
-- the third argument where the builtin runs and, when it is a string,
-- gives the empty string with its context without coercing it
-- (@prim_substring@ in primops.cc at 2.36.0); any other argument is
-- forced inside the coercion.
builtinSubstring :: (MonadEval m) => NixValue -> BuiltinArg -> BuiltinArg -> m NixValue
builtinSubstring startVal lenArg valueArg = do
  start <- expectInt startVal
  when (start < 0) (throwEvalError "negative start position in 'substring'")
  len <- argValue lenArg >>= expectInt
  if len == 0
    then
      argValue valueArg >>= \case
        VStr _ ctx -> pure (VStr BS.empty ctx)
        forced -> slice start len (pure forced)
    else slice start len (argValue valueArg)
  where
    slice start len value = do
      (s, ctx) <- coerceToStringInterp value
      let startPos = fromIntegral start
          -- Nix clamps len to available length (negative len means rest of string)
          available = BS.length s - startPos
          clampedLen =
            if len < 0
              then available
              else min (fromIntegral len) available
      -- Context is preserved through substring (matching real Nix).
      pure (VStr (BS.take clampedLen (BS.drop startPos s)) ctx)

-- ---------------------------------------------------------------------------
-- Builtin helpers
-- ---------------------------------------------------------------------------

-- | Build a thunk that defers @f arg@ - the application only happens when
-- the thunk is forced ('mkApplyThunk', upstream's @mkApp@).
deferApply :: (MonadCData m) => NixValue -> Thunk -> m Thunk
deferApply func argThunk = do
  fnThunk <- evaluated func
  mkApplyThunk fnThunk argThunk

-- | A thunk deferring @f name value@, the name passed as a string, as
-- upstream's @mapAttrs@ and @zipAttrsWith@ build one from two nested
-- @mkApp@s ('mkApply2Thunk').
-- A builtin that makes one per attribute shares one function cell across
-- them, as upstream's primops share @args[0]@.
deferApply2 :: (MonadCData m) => Thunk -> Symbol -> Thunk -> m Thunk
deferApply2 fnThunk name valueThunk = do
  nameThunk <- evaluated (mkStr (symbolText name))
  mkApply2Thunk fnThunk nameThunk valueThunk

-- | The non-copying path coercion: the path text verbatim, no context -
-- upstream's @coerceToString@ with @copyToStore = false@.
coercePathVerbatim :: (MonadEval m) => Text -> m (BS.ByteString, StringContext)
coercePathVerbatim p = pure (TE.encodeUtf8 p, emptyContext)

-- | The copy-to-store path coercion: the path becomes its source store
-- path, carried in the context - upstream's @copyToStore = true@.  Passed
-- into 'coerceToString' so a path reached through an attrset's @outPath@
-- (or a @__toString@ result) coerces exactly as the same path written
-- directly would.
coercePathToStore :: (MonadEval m) => Text -> m (BS.ByteString, StringContext)
coercePathToStore p = do
  (spText, ctx) <- sourcePathWithContext p
  pure (TE.encodeUtf8 spText, ctx)

-- | @builtins.toString@'s coercion: permissive, a path verbatim
-- (upstream's @coerceMore@ without @copyToStore@).  A refusal, and the
-- failure of a list's element, carry the line of context that names the
-- argument, as upstream's do.
coerceToStringPermissive :: (MonadEval m) => m NixValue -> m (BS.ByteString, StringContext)
coerceToStringPermissive = coerceToStringIn (Just "while evaluating the first argument passed to builtins.toString") CoerceMore force applyCell coercePathVerbatim

-- | Coerce a value to a string for a DERIVATION field (an env value or an
-- arg).  Like 'coerceToStringPermissive', but a path is copied into
-- the store: it becomes its source store path, with that path added to the
-- string context so it lands in the derivation's @inputSrcs@ - matching C++
-- Nix's copy-to-store coercion of paths in derivation arguments/environment.
coerceToStoreString :: (MonadEval m) => m NixValue -> m (BS.ByteString, StringContext)
coerceToStoreString = coerceToString CoerceMore force applyCell coercePathToStore

-- | Upstream's @coerceToString@ at its default arguments (@coerceMore =
-- false@, @copyToStore = true@): what string interpolation (@"${...}"@) and
-- every builtin taking a string that calls it without overrides use.  Like
-- 'coerceToString', but a path literal is copied into the store and replaced
-- by its source store path (with context), unlike 'builtins.toString', which
-- does not copy.
coerceToStringInterp :: (MonadEval m) => m NixValue -> m (BS.ByteString, StringContext)
coerceToStringInterp = coerceToString CoerceBasic force applyCell coercePathToStore

-- | The store path a path value coerces to, carrying its SCPlain
-- context - the copy-to-store coercion shared by interpolation,
-- derivation arguments/env values, @concatStringsSep@ and
-- @builtins.toJSON@.  Every path is copied under its base name, one
-- inside the store too: upstream's @copyPathToStore@ in eval.cc has no
-- store case, so a path that is exactly a store path is copied under its
-- @\<hash\>-\<name\>@ base name.  A string naming a store path, as
-- @builtins.storePath@ ('validateStorePath') and the fetchers
-- ('storePathString') give one, coerces to itself instead.
--
-- A path whose name ends in @.drv@ is refused before anything is read or
-- added, as @copyPathToStore@ refuses it, so this copy never puts a file
-- that is not a derivation under a derivation's name.
sourcePathWithContext :: (MonadEval m) => Text -> m (Text, StringContext)
sourcePathWithContext p = do
  when (".drv" `T.isSuffixOf` p) $
    throwEvalError "file names are not allowed to end in '.drv'"
  spText <- storeSourcePath Nothing p
  case parseStorePath defaultStoreDir spText of
    Just sp -> pure (spText, plainContext sp)
    Nothing -> pure (spText, mempty)

-- | The current system platform string.
currentSystemStr :: Text
currentSystemStr = case (System.Info.arch, System.Info.os) of
  ("x86_64", "mingw32") -> "x86_64-windows"
  ("x86_64", "darwin") -> "x86_64-darwin"
  ("aarch64", "darwin") -> "aarch64-darwin"
  ("aarch64", "linux") -> "aarch64-linux"
  ("x86_64", "linux") -> "x86_64-linux"
  (arch, os) -> T.pack arch <> "-" <> T.pack os

-- | Store dir with trailing slash, for building store paths.
storeDirPrefix :: Text
storeDirPrefix = defaultStoreDirText <> "/"

-- ---------------------------------------------------------------------------
-- Builtin implementations - numeric + context
-- ---------------------------------------------------------------------------

isPathVal :: NixValue -> Bool
isPathVal (VPath _) = True
isPathVal _ = False

builtinCeil :: (MonadEval m) => NixValue -> m NixValue
builtinCeil = roundToInt ceiling

builtinFloor :: (MonadEval m) => NixValue -> m NixValue
builtinFloor = roundToInt floor

-- | Upstream's @prim_ceil@ and @prim_floor@ (primops.cc, from 2.29.0),
-- given the rounding: the argument is read as a float, an integer
-- converted to the nearest one, and rounded, and the result is the
-- integer it names when that is in @[-2^63, 2^63)@.  Out of that range an
-- integer argument is refused as one whose result was undefined before
-- 2.29.0, and a float, NaN included, as out of range, printed as a default
-- ostream prints a double.  An integer argument whose result is
-- not itself is refused for the precision the conversion lost.
roundToInt :: (MonadEval m) => (Double -> Integer) -> NixValue -> m NixValue
roundToInt rounding arg = case arg of
  VFloat f -> maybe (throwEvalError ("NixFloat argument " <> formatXmlFloat f <> " is not in the range of NixInt")) (pure . VInt) (rounded f)
  VInt n -> case rounded (fromIntegral n) of
    Nothing -> throwEvalError (bug ("the NixInt argument " <> T.pack (show n) <> " caused undefined behavior in previous Nix versions."))
    Just r
      | r /= n -> throwEvalError (bug ("a loss of precision occurred in previous Nix versions because the NixInt argument " <> T.pack (show n) <> " was rounded to " <> T.pack (show r) <> "."))
      | otherwise -> pure (VInt n)
  other -> expectedFailure "a float" other
  where
    rounded f
      | isNaN f || isInfinite f = Nothing
      | otherwise =
          let r = rounding f
           in if r >= toInteger (minBound :: Int64) && r <= toInteger (maxBound :: Int64) then Just (fromInteger r) else Nothing
    bug said = "Due to a bug (see https://github.com/NixOS/nix/issues/12899) " <> said <> "\n\tFuture Nix versions might implement the correct behavior."

builtinDiscardContext :: (MonadEval m) => BuiltinArg -> m NixValue
builtinDiscardContext arg = mkStrBytes . fst <$> coerceToStringInterp (argValue arg)

-- | @builtins.unsafeDiscardOutputDependency@ - downgrade all-outputs (DrvDeep)
-- references to a plain (Opaque) reference on the same @.drv@ path, and KEEP
-- derivation-output (Built) references unchanged, matching upstream.
-- 'Set.map' also folds a downgraded element into an existing plain
-- reference on the same path.
builtinDiscardOutputDep :: (MonadEval m) => BuiltinArg -> m NixValue
builtinDiscardOutputDep arg = do
  (s, StringContext ctx) <- coerceToStringInterp (argValue arg)
  pure (VStr s (StringContext (Set.map downgrade ctx)))
  where
    downgrade (SCAllOutputs sp) = SCPlain sp
    downgrade other = other

-- | @builtins.addDrvOutputDependencies@ - the inverse of the
-- 'builtinDiscardOutputDep' downgrade for a single element: upgrade a plain
-- (Opaque) reference to a @.drv@ path into an all-outputs (DrvDeep) reference.
-- Upstream requires the string's context to have exactly one element and
-- errors on a derivation-output (Built) element or a non-@.drv@ plain path.
builtinAddDrvOutputDeps :: (MonadEval m) => BuiltinArg -> m NixValue
builtinAddDrvOutputDeps arg = do
  (s, StringContext ctx) <- coerceToStringInterp (argValue arg)
  case Set.toList ctx of
    [only] -> VStr s . StringContext . Set.singleton <$> upgrade only
    _ ->
      throwEvalError
        ( "builtins.addDrvOutputDependencies: the string must have exactly one "
            <> "context element, but has "
            <> T.pack (show (Set.size ctx))
        )
  where
    upgrade (SCPlain sp)
      | ".drv" `T.isSuffixOf` spName sp = pure (SCAllOutputs sp)
      | otherwise =
          throwEvalError
            ( "builtins.addDrvOutputDependencies: path "
                <> storePathToText defaultStoreDir sp
                <> " is not a derivation"
            )
    upgrade (SCAllOutputs sp) = pure (SCAllOutputs sp)
    upgrade (SCDrvOutput _ outName) =
      throwEvalError
        ( "builtins.addDrvOutputDependencies: can only act on derivations, not "
            <> "on a derivation output such as "
            <> outName
        )

-- | Check whether a string has any context elements.
builtinHasContext :: (MonadEval m) => NixValue -> m NixValue
builtinHasContext (VStr _ ctx) = pure (VBool (ctx /= emptyContext))
builtinHasContext other = expectedFailure "a string" other

-- | Return the context of a string as an attrset.
--
-- Each key is a store path string.  Each value is an attrset with:
--   - @path@: true if there's a SCPlain reference
--   - @allOutputs@: true if there's a SCAllOutputs reference
--   - @outputs@: list of output names from SCDrvOutput references
builtinGetContext :: (MonadEval m) => NixValue -> m NixValue
builtinGetContext (VStr _ (StringContext ctx)) =
  traverse contextEntryToAttrs (groupContextByPath (Set.toList ctx)) >>= valuesSet SetGetContext
builtinGetContext other = expectedFailure "a string" other

-- | Intermediate representation for grouping context elements by store path.
data ContextEntry = ContextEntry
  { cePath :: !Bool,
    ceAllOutputs :: !Bool,
    ceOutputs :: ![Text]
  }

-- | Group context elements by their store path.
groupContextByPath :: [StringContextElement] -> Map Text ContextEntry
groupContextByPath = foldl' addElement Map.empty
  where
    addElement acc (SCPlain sp) =
      Map.insertWith mergeEntry (spToText sp) (ContextEntry True False []) acc
    addElement acc (SCDrvOutput sp outName) =
      Map.insertWith mergeEntry (spToText sp) (ContextEntry False False [outName]) acc
    addElement acc (SCAllOutputs sp) =
      Map.insertWith mergeEntry (spToText sp) (ContextEntry False True []) acc
    -- 'Set.toList' feeds elements in ascending order and 'old' holds the
    -- earlier (smaller) output names, so 'old ++ new' keeps the rendered
    -- outputs list ascending, as upstream getContext produces it.
    mergeEntry new old =
      ContextEntry
        (cePath new || cePath old)
        (ceAllOutputs new || ceAllOutputs old)
        (ceOutputs old ++ ceOutputs new)
    -- Context keys are identity, not IO: always the canonical /nix/store
    -- spelling, never the platform file-path mapping.
    spToText = storePathToText defaultStoreDir

-- | Convert a ContextEntry to its attrset.
contextEntryToAttrs :: (MonadCData m) => ContextEntry -> m NixValue
contextEntryToAttrs entry = do
  outputs <- case ceOutputs entry of
    [] -> pure []
    names -> (\list -> [("outputs", list)]) <$> valuesList (map mkStr names)
  valuesSet SetGetContext . Map.fromList $
    [("path", VBool True) | cePath entry]
      ++ [("allOutputs", VBool True) | ceAllOutputs entry]
      ++ outputs

-- | Append context entries to a string from an attrset.
--
-- @builtins.appendContext string contextAttrset@ adds the specified
-- context elements to the string.
builtinAppendContext :: (MonadEval m) => NixValue -> BuiltinArg -> m NixValue
builtinAppendContext (VStr s ctx) contextArg =
  argValue contextArg >>= \case
    VAttrs contextAttrs -> do
      newCtx <- parseContextAttrs contextAttrs
      pure (VStr s (ctx <> newCtx))
    other -> addErrorTrace "while evaluating the second argument passed to builtins.appendContext" (expectedFailure "a set" other)
builtinAppendContext other _ = expectedFailure "a string" other

-- | Parse a context attrset into a StringContext as upstream's
-- prim_appendContext reads it (context.cc): the names @path@ and
-- @allOutputs@ are interned first, and the keys are walked in symbol
-- order, as its @Bindings@ are.  Each key is a store path, made valid
-- unless the store is read-only, and its value a set whose @path@,
-- @allOutputs@ and @outputs@ are read in that order, each checked and
-- refused in upstream's words, under the line of context upstream gives
-- the failure.  @outputs@ is one of the names the session interns as it
-- starts, as upstream's is a static symbol, so naming it interns nothing.
parseContextAttrs :: (MonadEval m) => AttrSet -> m StringContext
parseContextAttrs attrs = do
  pathName <- symbolIntern "path"
  allOutputsName <- symbolIntern "allOutputs"
  outputsName <- symbolIntern "outputs"
  elements <- mapM (keyContext pathName allOutputsName outputsName) =<< attrSetEntries attrs
  pure (StringContext (Set.fromList (concat elements)))
  where
    -- The key must parse as a store path, checked before its value is
    -- forced; a fabricated identity here would flow into derivation
    -- inputs.  The path is then made valid, before the value is forced.
    -- The value, a set naming the context wanted of the path, gets
    -- forceAttrs's line on its own refusal alone.
    keyContext pathName allOutputsName outputsName (name, entry) = do
      let key = symbolText name
      sp <- maybe (throwEvalError ("context key '" <> printSymbol key <> "' is not a store path")) pure (parseStorePath defaultStoreDir key)
      ensureStorePath sp
      wanted <-
        force (entryThunk entry) >>= \case
          VAttrs set -> pure set
          other -> addErrorTrace "while evaluating the value of a string context" (expectedFailure "a set" other)
      plain <- attrSetLookupSymbol pathName wanted >>= flagOf "path"
      allOutputs <- attrSetLookupSymbol allOutputsName wanted >>= flagOf "allOutputs"
      when allOutputs (requireDerivation "all-outputs" key)
      outputs <- attrSetLookupSymbol outputsName wanted >>= maybe (pure []) (outputNames key)
      pure ([SCPlain sp | plain] ++ [SCAllOutputs sp | allOutputs] ++ map (SCDrvOutput sp) outputs)

    -- forceBool gives its line to any failure, the flag's evaluation as
    -- well as its refusal.
    flagOf attr = maybe (pure False) (addErrorTrace ("while evaluating the `" <> attr <> "` attribute of a string context") . forceBool)

    -- forceList gives its line to its own refusal alone, and
    -- forceStringNoCtx gives an element's to any failure reading it.  A
    -- key that is not a derivation is refused before any element is read,
    -- and only when there is one.
    outputNames key thunk = do
      names <-
        force thunk >>= \case
          VList cl -> listThunks cl
          other -> addErrorTrace "while evaluating the `outputs` attribute of a string context" (expectedFailure "a list" other)
      unless (null names) (requireDerivation "derivation output" key)
      mapM (addErrorTrace "while evaluating an output name within a string context" . forceStringNoCtx >=> decodedText "builtins.appendContext") names

    -- Whether the key names a derivation is read off the key as written,
    -- as upstream's isDerivation reads it.
    requireDerivation kind key =
      unless (drvExtension `T.isSuffixOf` key) $
        throwEvalError ("tried to add " <> kind <> " context of " <> printSymbol key <> ", which is not a derivation, to a string")

-- | The operand is coerced to a string without a copy, as upstream's
-- @prim_baseNameOf@ coerces it (primops.cc at 2.36.0), forced inside the
-- coercion: an outPath or a __toString answers, an integer does not.
-- The rule is then textual, as upstream reads the string
-- ('lastComponentBytes'): one trailing @/@ is dropped and everything after
-- the final @/@ is the name, so a string ending in two or more slashes has
-- an empty one.
--
-- A path the coercion arrives at, written directly or behind an outPath
-- or a __toString, coerces to its last component ('canonBaseName'),
-- which the textual rule leaves as it is, having no slash in it.  The
-- textual rule alone would misread one path: the only root it knows is a
-- lone slash, and a root on Windows is a drive's (@C:\/@), whose slash it
-- would drop as a trailing one and name the drive.
builtinBaseNameOf :: (MonadEval m) => BuiltinArg -> m NixValue
builtinBaseNameOf arg = do
  (s, ctx) <- coerceToString CoerceBasic force applyCell pathBaseName (argValue arg)
  pure (VStr (lastComponentBytes s) ctx)
  where
    pathBaseName p = pure (TE.encodeUtf8 (canonBaseName p), emptyContext)

-- | A string operand's base name, as upstream reads one: a single
-- trailing @/@ is dropped unless it is the whole string, and the name is
-- what follows the last @/@ before it, so @"a/"@ is @"a"@ and @"a//"@ is
-- empty.  Read as bytes, since @/@ is one byte in UTF-8 and never occurs
-- inside a multi-byte sequence.
lastComponentBytes :: BS.ByteString -> BS.ByteString
lastComponentBytes t = BC.takeWhileEnd (/= '/') trimmed
  where
    trimmed = case BC.unsnoc t of
      Just (rest, '/') | not (BS.null rest) -> rest
      _ -> t

-- | String operands keep upstream's textual '/'-only rule
-- ('dirComponentBytes'); path operands may be native-spelled and split
-- separator-aware via 'canonDirName'.
builtinDirOf :: (MonadEval m) => NixValue -> m NixValue
builtinDirOf (VPath p) = pure (VPath (canonDirName p))
-- Only a path value stays a path (prim_dirOf); anything else is coerced
-- to a string without a copy, so a set whose outPath is a path gives a
-- string.
builtinDirOf other = do
  (s, ctx) <- coerceToString CoerceBasic force applyCell coercePathVerbatim (pure other)
  pure (VStr (dirComponentBytes s) ctx)

-- | Byte-level dir component for string operands: everything before the
-- last '/' byte, with upstream's "." / "/" edge results.
dirComponentBytes :: BS.ByteString -> BS.ByteString
dirComponentBytes t =
  case BC.elemIndexEnd '/' t of
    Nothing -> "."
    Just idx ->
      let dir = BS.take idx t
       in if BS.null dir then "/" else dir

builtinConcatLists :: (MonadEval m) => NixValue -> m NixValue
builtinConcatLists (VList cl) = do
  sublists <- listThunks cl >>= mapM forceThenExtractList
  thunksList (concat sublists)
  where
    forceThenExtractList thunk = do
      val <- force thunk
      case val of
        VList innerCl -> listThunks innerCl
        other -> expectedFailure "a list" other
builtinConcatLists other =
  expectedFailure "a list" other

builtinLessThan :: (MonadEval m) => NixValue -> NixValue -> m NixValue
builtinLessThan a b = VBool <$> nixCompare force a b

-- ---------------------------------------------------------------------------
-- Builtin implementations - arithmetic + bitwise
-- ---------------------------------------------------------------------------

-- | @prim_bitAnd@ and its kin (primops.cc at 2.24.9): both operands go
-- through @forceInt@, the left first.
bitwise :: (MonadEval m) => (Int64 -> Int64 -> Int64) -> NixValue -> BuiltinArg -> m NixValue
bitwise op a bArg = do
  x <- expectInt a
  y <- argValue bArg >>= expectInt
  pure (VInt (op x y))

-- ---------------------------------------------------------------------------
-- Builtin implementations - attr set higher-order
-- ---------------------------------------------------------------------------

-- | @prim_mapAttrs@ forces only the set: the function is applied in each
-- attribute's deferred application and never forced by the primop itself
-- (primops.cc at 2.24.9), so @mapAttrs (throw "a") { }@ is @{ }@.
builtinMapAttrs :: (MonadEval m) => BuiltinArg -> NixValue -> m NixValue
builtinMapAttrs funcArg (VAttrs attrs) =
  -- Each attr value is a deferred @f key val@, forced only on demand.
  do
    fnThunk <- argAsThunk funcArg
    VAttrs <$> attrSetMapWithKey SetMapAttrs (deferApply2 fnThunk) attrs
builtinMapAttrs _ other =
  expectedFailure "a set" other

-- | Formals for lambdas, an empty set for builtins, an error otherwise,
-- functor sets included: upstream's primop never consults
-- @__functionArgs@ (nixpkgs lib.functionArgs handles that in Nix).
-- Each attribute is at its formal's position, as @prim_functionArgs@
-- inserts it (primops.cc at 2.24.9 and 2.36.0).
builtinFunctionArgs :: (MonadEval m) => NixValue -> m NixValue
builtinFunctionArgs (VLambda _ formals code) = lambdaCodeFormalPositions code >>= formalsToAttrs formals . Map.fromList
builtinFunctionArgs (VBuiltin _ _) = valuesSet SetFunctionArgs Map.empty
builtinFunctionArgs _ = throwEvalError "'functionArgs' requires a function"

-- | A function's formals as @functionArgs@ gives them, each at the
-- position given for it.
formalsToAttrs :: (MonadEval m) => EvalFormals -> Map Symbol PosIdx -> m NixValue
formalsToAttrs (EFName _) _ = valuesSet SetFunctionArgs Map.empty
formalsToAttrs (EFSet formals _) positions = formalsListToAttrs positions formals
formalsToAttrs (EFNamedSet _ formals _) positions = formalsListToAttrs positions formals

-- | The set of formals, each at its position.  Every closure's formals are
-- decoded from the code it holds, so a formal that code gives no position
-- is one only a corrupt bytecode store holds.
formalsListToAttrs :: (MonadEval m) => Map Symbol PosIdx -> [EvalFormal] -> m NixValue
formalsListToAttrs positions formals =
  traverse entry (Map.fromList [(efName f, f) | f <- formals])
    >>= fmap VAttrs . attrSetFromSymbolEntries SetFunctionArgs
  where
    entry formal = case Map.lookup (efName formal) positions of
      Just pos -> AttrEntry pos <$> evaluated (VBool (hasDefault (efDefault formal)))
      Nothing -> corruptBytecode "formal" (symbolText (efName formal))

-- | Upstream's @prim_zipAttrsWith@ (primops.cc): the function is forced and
-- checked as @forceFunction@ checks it before the list is forced, so it
-- fails on a first argument that is not a function whatever the list holds.
-- The list's sets are forced first to last, and each name any of them binds
-- gathers its values in list order, under the name's symbol.
builtinZipAttrsWith :: (MonadEval m) => NixValue -> BuiltinArg -> m NixValue
builtinZipAttrsWith func listArg = do
  _ <- expectFunction func
  argValue listArg >>= \case
    VList cl -> listThunks cl >>= mapM forceToAttrSet >>= zipSets
    other -> expectedFailure "a list" other
  where
    zipSets attrSets = do
      fnThunk <- evaluated func
      gathered <- foldM (attrSetFoldM gather) Map.empty attrSets
      -- Lazy: each result is a deferred f(name)(values) thunk, not eagerly
      -- evaluated.  Critical for nixpkgs evalModules fixpoint - config is a
      -- self-referencing lazy attrset that must be COMPUTED (holding the lazy
      -- result) before any individual attribute thunks are forced.
      results <- Map.traverseWithKey (deferZip fnThunk) gathered
      VAttrs <$> attrSetFromSymbols SetZipAttrsWith results
    forceToAttrSet thunk = do
      val <- force thunk
      case val of
        VAttrs attrs -> pure attrs
        other -> expectedFailure "a set" other
    gather seen name entry = pure (Map.alter (Just . maybe (Seq.singleton (entryThunk entry)) (Seq.|> entryThunk entry)) name seen)
    deferZip fnThunk name values = do
      valueList <- thunksList (toList values) >>= evaluated
      deferApply2 fnThunk name valueList

-- ---------------------------------------------------------------------------
-- Builtin implementations - string manipulation
-- ---------------------------------------------------------------------------

-- | The lists are forced and their lengths compared, and every @from@
-- string forced, before the subject is, as upstream reads them.
builtinReplaceStrings ::
  (MonadEval m) => NixValue -> BuiltinArg -> BuiltinArg -> m NixValue
builtinReplaceStrings (VList fromCl) toArg inputArg = do
  toCl <-
    argValue toArg >>= \case
      VList cl -> pure cl
      other -> expectedFailure "a list" other
  fromThunks <- listThunks fromCl
  toThunks <- listThunks toCl
  when (length fromThunks /= length toThunks) $
    throwEvalError "'from' and 'to' arguments passed to builtins.replaceStrings have different lengths"
  froms <- mapM forceStr fromThunks
  (input, inputCtx) <-
    argValue inputArg >>= \case
      VStr bytes ctx -> pure (bytes, ctx)
      other -> expectedFailure "a string" other
  -- Match-gated replacement forcing, as upstream: a 'to' element is
  -- forced - and its context joins the result - only the first time its
  -- pattern matches, memoized per index.  An unmatched replacement is
  -- never evaluated, so it may throw or diverge harmlessly.
  --
  -- Matching and stepping are byte-level, as upstream: an empty @from@
  -- element inserts between BYTES, so a 2-byte character gets a
  -- replacement inside it.  Chunks accumulate reversed, one BS.concat
  -- at the end.
  let rules = zip3 [0 :: Int ..] (map fst froms) toThunks
      findRule txt =
        listToMaybe [r | r@(_, from, _) <- rules, BS.null from || from `BS.isPrefixOf` txt]
      forcedTo memo (i, _, toThunk) = case Map.lookup i memo of
        Just hit -> pure (hit, memo)
        Nothing -> do
          forced <- forceStr toThunk
          pure (forced, Map.insert i forced memo)
      step remaining acc memo = case (BS.uncons remaining, findRule remaining) of
        (Nothing, Nothing) -> pure (acc, memo)
        -- At end of string, still check for an empty-from match.
        (Nothing, Just rule) -> do
          ((to, _), advanced) <- forcedTo memo rule
          pure (to : acc, advanced)
        (Just (byte, after), Nothing) -> step after (BS.singleton byte : acc) memo
        (Just (byte, after), Just rule@(_, from, _)) -> do
          ((to, _), advanced) <- forcedTo memo rule
          if BS.null from
            then -- empty-from: insert replacement then advance ONE BYTE
              step after (BS.singleton byte : to : acc) advanced
            else step (BS.drop (BS.length from) remaining) (to : acc) advanced
  (revChunks, forcedTos) <- step input [] Map.empty
  let mergedCtx = inputCtx <> mconcat (map snd (Map.elems forcedTos))
  pure (VStr (BS.concat (reverse revChunks)) mergedCtx)
  where
    forceStr thunk = do
      val <- force thunk
      case val of
        VStr s ctx -> pure (s, ctx)
        other -> expectedFailure "a string" other
builtinReplaceStrings other _ _ = expectedFailure "a list" other

-- ---------------------------------------------------------------------------
-- Builtin implementations - regex (POSIX ERE via regex-tdfa)
-- ---------------------------------------------------------------------------

-- ---------------------------------------------------------------------------
-- Regex compilation cache
-- ---------------------------------------------------------------------------

-- | Global regex compilation cache, the one place a compiled pattern
-- lives: no value holds one, and @match@ and @split@ take their pattern
-- as a string and compile it here on each call, as upstream keeps its
-- compiled @std::regex@ in a cache keyed by the pattern rather than in
-- the value of a partial application (@RegexCache@ in primops.cc).  Keyed
-- by the raw pattern bytes (match and split share entries).  A memo of a
-- pure function, so the one process-wide table is safe to create outside
-- any monad: a pattern compiles to the same regex whether the cache answers
-- or the compiler does.  It holds no C memory, so no root of the C data
-- layer is in it.
{-# NOINLINE regexCacheRef #-}
regexCacheRef :: IORef (Map BS.ByteString RE.Regex)
regexCacheRef = unsafePerformIO (newIORef Map.empty)

-- | Compile options matching C++ Nix's POSIX ERE semantics: no multiline
-- mode, so @^@\/@$@ anchor only at the string boundaries and @.@ (and a
-- negated bracket class) match a newline.  regex-tdfa's default has
-- multiline=True, which silently diverges on any subject containing @\n@.
wholeStringCompOpt :: RE.CompOption
wholeStringCompOpt = RE.defaultCompOpt {RE.multiline = False}

-- | Compile a regex from its raw pattern bytes, using the global cache to
-- avoid recompilation.  Compiling from bytes makes the PATTERN byte-level
-- too, matching upstream: a multi-byte character in the pattern is a
-- sequence of single-byte atoms, so it lines up with byte-level subjects.
-- Returns Nothing for invalid patterns.  Pure for the reason the cache
-- is ('regexCacheRef'); NOINLINE keeps GHC from inlining and floating
-- the cache's reads and writes.
{-# NOINLINE cachedCompileRegex #-}
cachedCompileRegex :: BS.ByteString -> Maybe RE.Regex
cachedCompileRegex pat =
  unsafePerformIO $ do
    cache <- atomicModifyIORef' regexCacheRef (\c -> (c, c))
    case Map.lookup pat cache of
      Just compiled -> pure (Just compiled)
      Nothing -> case RE.makeRegexOptsM wholeStringCompOpt RE.defaultExecOpt pat :: Maybe RE.Regex of
        Nothing -> pure Nothing
        Just compiled -> do
          atomicModifyIORef' regexCacheRef (\c -> (Map.insert pat compiled c, ()))
          pure (Just compiled)

-- ---------------------------------------------------------------------------
-- Regex builtins
-- ---------------------------------------------------------------------------

-- | @builtins.match regex str@: match a POSIX ERE against a string.
-- The regex must match the ENTIRE string (like C++ Nix's regex_match).
-- Returns @null@ if no match, or a list of capture group strings
-- (@null@ for non-participating groups).
builtinMatch :: (MonadEval m) => NixValue -> BuiltinArg -> m NixValue
builtinMatch patternVal subjectArg = do
  compiled <- compiledPattern patternVal
  argValue subjectArg >>= \case
    VStr str _ -> matchWithCompiled compiled str
    other -> expectedFailure "a string" other

-- | The pattern of @match@ or @split@, compiled.  Upstream reads the
-- pattern with @forceStringNoCtx@ and compiles it before it forces the
-- subject (@prim_match@ and @prim_split@ in primops.cc), so a pattern
-- with context is refused, and one that does not compile is refused in
-- upstream's words.
compiledPattern :: (MonadEval m) => NixValue -> m RE.Regex
compiledPattern patternVal = do
  pat <- structuredStringValue RefuseContext patternVal
  maybe (throwEvalError ("invalid regular expression '" <> bytesToTextLossy pat <> "'")) pure (cachedCompileRegex pat)

-- | The result of @match@ for a compiled pattern and a subject's bytes.
--
-- Whole-string semantics via a span check on the leftmost-longest match:
-- if any whole-string match exists it starts at 0, and POSIX picks the
-- longest match at the leftmost start, so the reported match spans the
-- whole subject exactly when a whole-string match exists.  This is what
-- regex_match gives C++ Nix; textual @^...$@ anchoring is NOT equivalent
-- (it misparses top-level alternation).
matchWithCompiled :: (MonadEval m) => RE.Regex -> BS.ByteString -> m NixValue
matchWithCompiled compiled str =
  case RE.matchOnceText compiled str of
    Just (beforeMatch, match, afterMatch)
      | BS.null beforeMatch,
        BS.null afterMatch ->
          -- match is an Array of (bytes, (offset, len)) pairs.
          -- Index 0 is the full match; indices 1.. are capture groups.
          valuesList (map captureGroupValue (drop 1 (Array.elems match)))
    _ -> pure VNull

-- | A capture group of a match: its bytes, or null for a group that did
-- not participate (offset -1), as C++ Nix yields for one rather than the
-- empty string.
captureGroupValue :: (BS.ByteString, (Int, Int)) -> NixValue
captureGroupValue (s, (off, _))
  | off < 0 = VNull
  | otherwise = mkStrBytes s

-- | @builtins.split regex str@: split a string by a POSIX ERE.
-- Returns an alternating list of non-matched strings and match-group lists.
-- Example: @split "(x)" "axbxc"@ yields @["a" ["x"] "b" ["x"] "c"]@
builtinSplit :: (MonadEval m) => NixValue -> BuiltinArg -> m NixValue
builtinSplit patternVal subjectArg = do
  compiled <- compiledPattern patternVal
  argValue subjectArg >>= \case
    VStr str ctx -> splitPieces compiled str ctx >>= valuesList
    other -> expectedFailure "a string" other

-- | The elements of @split@'s list for a subject.  A subject the pattern
-- does not match is the one element, context and all, as upstream
-- returns its argument there (@prim_split@ in primops.cc); the pieces of one
-- it matches carry no context, as upstream's do.
splitPieces :: (MonadCData m) => RE.Regex -> BS.ByteString -> StringContext -> m [NixValue]
splitPieces compiled str ctx = case matchAllText compiled str of
  [] -> pure [VStr str ctx]
  matches -> buildSplitResult str 0 matches

-- | Build the alternating list for builtins.split.  Offsets from the
-- ByteString regex instance are byte offsets, so slicing is O(1)
-- 'BS.take'/'BS.drop'.
buildSplitResult :: (MonadCData m) => BS.ByteString -> Int -> [Array.Array Int (BS.ByteString, (Int, Int))] -> m [NixValue]
buildSplitResult remaining pos [] =
  -- No more matches - emit the rest of the string.
  pure [mkStrBytes (BS.drop pos remaining)]
buildSplitResult remaining pos (match : rest) = do
  let elems = Array.elems match
      (_, (matchStart, matchLen)) = case elems of
        (full : _) -> full
        [] -> ("", (pos, 0)) -- defensive: should not happen from matchAllText
        -- Bytes before this match
      before = BS.take (matchStart - pos) (BS.drop pos remaining)
      -- Continue after this match
      afterPos = matchStart + matchLen
  -- Capture groups (indices 1..), each as 'match' gives it.
  groups <- valuesList (map captureGroupValue (drop 1 elems))
  (\later -> mkStrBytes before : groups : later) <$> buildSplitResult remaining afterPos rest

-- | Upstream reads both versions with @forceStringNoCtx@, the first
-- before the second (@prim_compareVersions@ in primops.cc).
builtinCompareVersions :: (MonadEval m) => NixValue -> BuiltinArg -> m NixValue
builtinCompareVersions first secondArg = do
  a <- structuredStringValue RefuseContext first
  b <- argValue secondArg >>= structuredStringValue RefuseContext
  pure (VInt (compareVersionParts (splitVersionStr a) (splitVersionStr b)))

-- | Convert 'Ordering' to the Nix compareVersions convention: -1, 0, 1.
ordToNix :: Ordering -> Int64
ordToNix LT = -1
ordToNix EQ = 0
ordToNix GT = 1

compareVersionParts :: [BS.ByteString] -> [BS.ByteString] -> Int64
compareVersionParts [] [] = 0
-- When one version runs out, Nix pads the shorter side with an empty
-- component and keeps comparing - so "1.0" > "1.0pre" (empty sorts AFTER
-- "pre"), not "<" as a naive length comparison would give.
compareVersionParts [] (b : bs) =
  case compareComponent "" b of
    EQ -> compareVersionParts [] bs
    cmp -> ordToNix cmp
compareVersionParts (a : as) [] =
  case compareComponent a "" of
    EQ -> compareVersionParts as []
    cmp -> ordToNix cmp
compareVersionParts (a : as) (b : bs) =
  case compareComponent a b of
    EQ -> compareVersionParts as bs
    cmp -> ordToNix cmp

-- | Byte-level alpha classification, as upstream (C @isalpha@ over
-- bytes): a non-ASCII letter is a separator, never an alphabetic
-- component.  Digits need no counterpart - 'isDigit' is @0-9@ only.
isVersionAlpha :: Char -> Bool
isVersionAlpha c = isAsciiLower c || isAsciiUpper c

compareComponent :: BS.ByteString -> BS.ByteString -> Ordering
compareComponent a b
  | a == b = EQ
  | allDigits a && allDigits b = compare (readInt a) (readInt b)
  -- "pre" sorts before everything else (Nix pre-release convention)
  | a == "pre" = LT
  | b == "pre" = GT
  | a == "" = LT
  | b == "" = GT
  -- Alphabetic components sort before numeric in Nix
  | isAlphaComp a && allDigits b = LT
  | allDigits a && isAlphaComp b = GT
  | otherwise = compare a b
  where
    allDigits t = not (BS.null t) && BC.all isDigit t
    isAlphaComp t = case BC.uncons t of
      Just (c, _) -> isVersionAlpha c
      Nothing -> False
    readInt :: BS.ByteString -> Int64
    readInt = BC.foldl' (\acc c -> acc * 10 + fromIntegral (digitToInt c)) (0 :: Int64)

splitVersionStr :: BS.ByteString -> [BS.ByteString]
splitVersionStr t
  | BS.null t = []
  | otherwise =
      let (component, rest) = spanComponent t
       in component : splitVersionAfterComponent rest

splitVersionAfterComponent :: BS.ByteString -> [BS.ByteString]
splitVersionAfterComponent t = case BC.uncons t of
  Nothing -> []
  -- '.' and '-' are both component separators in Nix's version grammar, so a
  -- '-' is skipped, not emitted as a one-character component.
  Just (sep, rest) | sep == '.' || sep == '-' -> splitVersionStr rest
  Just _ -> splitVersionStr t

spanComponent :: BS.ByteString -> (BS.ByteString, BS.ByteString)
spanComponent t = case BC.uncons t of
  Nothing -> ("", "")
  Just (c, rest)
    | isDigit c -> BC.span isDigit t
    | isVersionAlpha c -> BC.span isVersionAlpha t
    | otherwise -> (BS.take 1 t, rest)

builtinSplitVersion :: (MonadEval m) => NixValue -> m NixValue
builtinSplitVersion val = do
  s <- structuredStringValue RefuseContext val
  valuesList (map mkStrBytes (splitVersionComponents s))

splitVersionComponents :: BS.ByteString -> [BS.ByteString]
splitVersionComponents t = case BC.uncons t of
  Nothing -> []
  Just ('.', rest) -> splitVersionComponents rest
  Just (c, _)
    | isDigit c ->
        let (digits, rest) = BC.span isDigit t
         in digits : splitVersionComponents rest
    | isVersionAlpha c ->
        let (alpha, rest) = BC.span isVersionAlpha t
         in alpha : splitVersionComponents rest
    | otherwise ->
        -- Non-alphanumeric separator byte (e.g. '-', '_'): consume it
        splitVersionComponents (BS.drop 1 t)

builtinParseDrvName :: (MonadEval m) => NixValue -> m NixValue
builtinParseDrvName val = do
  (name, version) <- parseName <$> structuredStringValue RefuseContext val
  valuesSet SetParseDrvName (Map.fromList [("name", mkStrBytes name), ("version", mkStrBytes version)])

-- | A derivation name's name and version, split at 'drvNameDash' over
-- the string's bytes; the version is empty when nothing splits it.
parseName :: BS.ByteString -> (BS.ByteString, BS.ByteString)
parseName t = maybe (t, "") (\at -> (BS.take at t, BS.drop (at + 1) t)) (drvNameDash BC.uncons t)

-- ---------------------------------------------------------------------------
-- Builtin implementations - serialization + hashing
-- ---------------------------------------------------------------------------

builtinToJSON :: (MonadEval m) => BuiltinArg -> m NixValue
builtinToJSON arg = do
  (json, ctx) <- valueToJSON (argValue arg)
  pure (VStr (renderJson json) ctx)

-- | The JSON of a value, with the context of every string it holds.
-- Strings decode strictly: upstream's serializer (nlohmann) REJECTS
-- invalid UTF-8, so invalid bytes are an eval error, matching upstream.
-- 'Nix.Json.renderJson' writes the result; @builtins.toJSON@ and a
-- structured-attributes derivation's @__json@ share both halves, as
-- upstream's share @printValueAsJSON@.
--
-- The value comes as the action that gives it forced, which runs inside
-- the call frame the writer takes for it: upstream's @printValueAsJSON@
-- adds a level of call depth and then forces its @Value@
-- (value-to-json.cc at 2.36.0), for a list's elements and a set's members
-- as for the value itself, so a value that holds itself runs out of
-- frames.  A path is copied to the store.
--
-- A failure to write a list's element gains
-- @while evaluating list element at index N@, and one to write a set's
-- member @while evaluating attribute \'name\'@, outside the lines the
-- failure gathered below it, here and in 'resultAsJson'.
valueToJSON :: (MonadEval m) => m NixValue -> m (Json, StringContext)
valueToJSON = jsonOf ForceValues JsonPathCopied

-- | The bytes @nix-instantiate --eval --json@ writes for a result: its
-- JSON as @builtins.toJSON@ writes it, a path copied to the store, then a
-- newline.  A result is evaluated to its first constructor, so what the
-- writer reaches beyond it is forced under 'ForceValues' (@--strict@) and
-- otherwise is only what evaluation has forced already.
resultAsJson :: (MonadEval m) => Forcing -> NixValue -> m BS.ByteString
resultAsJson forcing result = do
  (json, _) <- jsonOf forcing JsonPathCopied (pure result)
  pure (renderJson json <> "\n")

-- | The bytes @nix-instantiate --eval --raw@ writes for a result: the
-- string interpolation makes of it, a path copied to the store, with
-- nothing after it.  A refusal of the coercion carries the line of
-- context upstream gives it.
resultAsString :: (MonadEval m) => NixValue -> m BS.ByteString
resultAsString result =
  fst <$> coerceToStringIn (Just "while generating the nix-instantiate output") CoerceBasic force applyCell coercePathToStore (pure result)

-- | How the JSON writer writes a path: upstream's @copyToStore@.
data JsonPath
  = -- | Its source store path, with that path as context.
    JsonPathCopied
  | -- | Its own absolute text.
    JsonPathVerbatim

-- | 'valueToJSON', given whether the writer forces what it reaches and
-- how a path is written.  A cell it reaches without forcing and that was
-- never forced is refused ('jsonCell'), where upstream's writer meets a
-- value that is no JSON.
jsonOf :: (MonadEval m) => Forcing -> JsonPath -> m NixValue -> m (Json, StringContext)
jsonOf forcing paths forced =
  withCallFrame $
    forced >>= \case
      VNull -> pure (JsonNull, emptyContext)
      VBool b -> pure (JsonBool b, emptyContext)
      VInt n -> pure (JsonInt (toInteger n), emptyContext)
      VFloat f -> pure (JsonFloat f, emptyContext)
      VStr s ctx -> do
        decoded <- decodedText "builtins.toJSON" s
        pure (JsonString decoded, ctx)
      VList cl -> do
        results <- listThunks cl >>= mapM jsonElement . zip [0 :: Int ..]
        pure (JsonArray (map fst results), mconcat (map snd results))
      -- A set is peeled ('peelToStringOutPath'), a @__toString@ on the way
      -- having to end in a string or a path.  What is left that is no set
      -- is written as a value of its own, a path reached through a
      -- @__toString@ as its own text, upstream's historical quirk; a set
      -- left is an object, so an @outPath@ that is a set without either
      -- attribute is written in the place of the set holding it.  The
      -- members are written inside the peel, so their lines are inside the
      -- lines of the sets peeled to reach them.
      value@(VAttrs _) ->
        peelToStringOutPath StringResult force applyCell value $ \route -> \case
          VAttrs members -> do
            results <- attrSetToAscList members >>= mapM jsonMember
            pure (JsonObject (Map.fromAscList [(key, json) | (key, json, _) <- results]), mconcat [ctx | (_, _, ctx) <- results])
          peeled -> jsonOf forcing (case route of ThroughToString -> JsonPathVerbatim; WithoutToString -> paths) (pure peeled)
      VPath p -> case paths of
        JsonPathCopied -> do
          (spText, ctx) <- sourcePathWithContext p
          pure (JsonString spText, ctx)
        JsonPathVerbatim -> pure (JsonString p, emptyContext)
      -- A function is refused naming its type, as upstream's
      -- printValueAsJSON does (value-to-json.cc).
      function@(VLambda {}) -> throwEvalError ("cannot convert " <> typeName function <> " to JSON")
      function@(VBuiltin _ _) -> throwEvalError ("cannot convert " <> typeName function <> " to JSON")
  where
    -- Each line wraps the whole write of its part, the part's call frame and
    -- the force of its cell included, so a failure of any of them gains it.
    jsonElement (index, thunk) =
      addErrorTrace ("while evaluating list element at index " <> T.pack (show index)) (jsonOf forcing paths (jsonCell forcing thunk))
    jsonMember (key, thunk) = do
      (json, ctx) <- addErrorTrace ("while evaluating attribute '" <> key <> "'") (jsonOf forcing paths (jsonCell forcing thunk))
      pure (key, json, ctx)

-- | The value in a cell as the JSON writer reaches it: forced, or as
-- evaluation left it, where a cell never forced is refused as upstream
-- refuses a value in its state, naming what it is: a thunk, a function
-- application or a black hole ('readThunkValueOrKind').
jsonCell :: (MonadEval m) => Forcing -> Thunk -> m NixValue
jsonCell ForceValues cell = force cell
jsonCell ReadForced cell = readThunkValueOrKind cell >>= either (\kind -> throwEvalError ("cannot convert " <> kind <> " to JSON")) pure

-- | The value in a cell as the XML writer reaches it: forced under
-- 'ForceValues', and under 'ReadForced' the value the cell holds, or
-- 'Nothing' for one that was never forced, or whose force is running.
reachCell :: (MonadEval m) => Forcing -> Thunk -> m (Maybe NixValue)
reachCell ForceValues cell = Just <$> force cell
reachCell ReadForced cell = readThunkValue cell

-- | Upstream reads the string's bytes with nlohmann's SAX parser
-- (json-to-value.cc), which 'parseJsonBytesInto' follows, as it does for
-- the builder's @__json@: strict RFC 8259, so a trailing comma, a raw
-- control character, a lone surrogate or a string that is not UTF-8 is
-- refused, with nlohmann's message.  'NixRange' keeps every integer a
-- 'VInt' can hold.
builtinFromJSON :: (MonadEval m) => NixValue -> m NixValue
builtinFromJSON val = do
  s <- structuredStringValue RefuseContext val
  case parseJsonBytesInto NixRange fromJSONBuilder s of
    Right value -> value
    -- Upstream's prim_fromJSON adds this line to a refusal of its parser
    -- (primops.cc); the integer range is its consumer's own error.
    Left (MalformedJson message) -> addErrorTrace "while decoding a JSON string" (throwEvalError message)
    Left (IntegerOutOfRange message) -> throwEvalError message

parseHex4 :: Text -> Maybe (Int, Text)
parseHex4 t
  | T.length t >= 4 =
      let hex = T.take 4 t
       in if T.all isHexDigit hex
            then Just (readHex4 hex, T.drop 4 t)
            else Nothing
  | otherwise = Nothing

readHex4 :: Text -> Int
readHex4 = T.foldl' (\acc c -> acc * 16 + digitToInt c) 0

-- | The value upstream's SAX consumer, @JSONSax@ (json-to-value.cc), makes
-- of each JSON value.  An object interns a member's name as the parse
-- reaches it, before the names in the member's value
-- (@JSONObjectState::key@), so names new to the symbol table take their
-- place in document order.  A name the object repeats keeps the symbol its
-- first occurrence took and takes its last value, as @insert_or_assign@
-- assigns it; the value it replaces is still made, and the names in it
-- interned.
fromJSONBuilder :: (MonadCData m) => JsonBuilder (m NixValue)
fromJSONBuilder =
  JsonBuilder
    { buildNull = pure VNull,
      buildBool = pure . VBool,
      buildInt = pure . VInt . fromInteger,
      buildFloat = pure . VFloat,
      buildString = pure . mkStr,
      buildArray = sequence >=> valuesList,
      buildObject = foldM addMember Map.empty >=> fmap VAttrs . attrSetFromSymbols SetFromJSON
    }
  where
    addMember !made (name, makeValue) = do
      sym <- symbolIntern name
      thunk <- makeValue >>= evaluated
      pure (Map.insert sym thunk made)

-- | Upstream reads the algorithm with @forceStringNoCtx@ before it forces
-- the string hashed, whose context it discards (@prim_hashString@ in
-- primops.cc).
builtinHashString :: (MonadEval m) => NixValue -> BuiltinArg -> m NixValue
builtinHashString algoVal inputArg = do
  algoName <- decodedText "builtins.hashString" =<< structuredStringValue RefuseContext algoVal
  -- The algorithm is checked before the string is forced, as upstream
  -- checks it.
  digest <- refusing (hexDigestOf algoName)
  argValue inputArg >>= \case
    -- The payload IS the hashed bytes - no encode step, so a mid-codepoint
    -- substring hashes to the sha256 of exactly those bytes, as upstream.
    VStr input _ -> pure (mkStr (digest input))
    other -> expectedFailure "a string" other

digestToHex :: (BA.ByteArrayAccess a) => a -> Text
digestToHex = bytesToHexText . BA.convert

-- ---------------------------------------------------------------------------
-- Builtin implementations - deep evaluation
-- ---------------------------------------------------------------------------

-- | @builtins.deepSeq a b@.  @prim_deepSeq@ forces the first argument
-- deeply before it forces the second (primops.cc at 2.24.9), so the
-- second is taken unforced.  'builtinTrace' and 'builtinWarn' take theirs
-- unforced for the same reason: @prim_trace@ prints and @prim_warn@ warns
-- before forcing the second.
builtinDeepSeq :: (MonadEval m) => BuiltinArg -> BuiltinArg -> m NixValue
builtinDeepSeq first second = forced >> argValue second
  where
    forced = case first of
      ArgDeferred thunk -> void (deepForceCell Set.empty thunk)
      ArgForced value -> deepForce value

-- | Force every value inside a value, through its lists and sets, as
-- upstream's @forceValueDeep@ does for @builtins.deepSeq@ and
-- @nix-instantiate --eval --strict@ (eval.cc at 2.36.0): a list's elements
-- first to last, and a set's values in the order the set holds them, by
-- the symbols of their names, so of two values that fail, the one whose
-- name was interned first fails first.  Upstream adds a level of call
-- depth for each @Value@ it comes to and then enters it once, so a value
-- reached twice is forced once, one that holds itself, as a derivation
-- does through its @all@ and output attributes, is not entered without
-- end, and one nested past the ceiling is refused.  The cell holding a
-- value is its identity here: every cell the walk enters is reached from
-- the value handed over, which is older than every force the walk runs, so
-- no close of one frees a cell the walk has entered ("Nix.Eval.CRegion"),
-- and a cell is one value for the whole force.  The value handed over
-- here is evaluated already and has no cell, so it is not entered by
-- one; what it holds is.
deepForce :: (MonadEval m) => NixValue -> m ()
deepForce = void . withCallFrame . deepForceInside Set.empty

-- | 'deepForce' of what a value already entered holds, given the cells
-- entered so far, giving those entered after.
deepForceInside :: (MonadEval m) => Set.Set CThunkPtr -> NixValue -> m (Set.Set CThunkPtr)
deepForceInside entered (VList cl) = listThunks cl >>= foldM deepForceCell entered
deepForceInside entered (VAttrs attrs) = attrSetFoldM (\seen _ entry -> deepForceCell seen (entryThunk entry)) entered attrs
deepForceInside entered _ = pure entered

-- | 'deepForce' of the value a cell holds, forced inside the frame taken
-- for it.  The frame is taken before the cell is looked up among those
-- entered, as upstream adds its level first.
deepForceCell :: (MonadEval m) => Set.Set CThunkPtr -> Thunk -> m (Set.Set CThunkPtr)
deepForceCell entered thunk =
  withCallFrame $
    if Set.member cell entered
      then pure entered
      else force thunk >>= deepForceInside (Set.insert cell entered)
  where
    cell = unThunk thunk

-- | @builtins.seq a b@ - evaluate @a@ to WHNF, then return @b@.
builtinSeq :: (MonadEval m) => NixValue -> NixValue -> m NixValue
builtinSeq !_first = pure

-- | @builtins.trace msg val@ - report @msg@ ('emitTrace'), then force
-- and return @val@.
builtinTrace :: (MonadEval m) => BuiltinArg -> BuiltinArg -> m NixValue
builtinTrace msgArg result = emitTrace msgArg >> argValue result

-- | @builtins.traceVerbose msg val@: @builtins.trace@ under
-- @trace-verbose@, and otherwise @val@ alone.  Upstream binds the name to
-- @prim_trace@ or to @prim_second@ by the setting (primops.cc at 2.24.9),
-- and @prim_second@ never forces its first argument, so both are taken
-- unforced and @traceVerbose (throw "a") 1@ is @1@ without the setting.
builtinTraceVerbose :: (MonadEval m) => BuiltinArg -> BuiltinArg -> m NixValue
builtinTraceVerbose msgArg result = do
  policy <- evalPolicy
  when (epTraceVerbose policy) (emitTrace msgArg)
  argValue result

-- | Force the message and report it at upstream's error level, as
-- @prim_trace@ reports it (@printError@).  A message that is not a
-- string is printed from the cell it was read from, as upstream's
-- @prim_trace@ prints its argument's @Value@, so a list that holds itself
-- is marked repeated at the first element that is the list.
emitTrace :: (MonadEval m) => BuiltinArg -> m ()
emitTrace msgArg = do
  msgVal <- argValue msgArg
  logMessageAt LevelError . TE.encodeUtf8 . ("trace: " <>) =<< case msgVal of
    VStr s _ -> pure (bytesToTextLossy s)
    other -> printValueFrom PrintInFull (argCell msgArg) other
  where
    argCell (ArgDeferred thunk) = Just thunk
    argCell (ArgForced _) = Nothing

-- | @builtins.warn msg val@ - report a warning ('emitWarning'), then
-- force and return @val@.
--
-- The message must be a string: upstream's @prim_warn@ forces it with
-- @forceString@ (primops.cc at 2.24.9), leaving room to extend the
-- argument later, where @builtins.trace@ prints any value.
builtinWarn :: (MonadEval m) => NixValue -> BuiltinArg -> m NixValue
builtinWarn msgVal result = emitWarning msgVal >> argValue result

-- | Upstream logs the message as a warning from an expression, which its
-- logger prefixes @evaluation warning:@, at its warning level, as it logs
-- its own ('warnMessage').
emitWarning :: (MonadEval m) => NixValue -> m ()
emitWarning msgVal = case msgVal of
  VStr s _ -> logMessageAt LevelWarn (TE.encodeUtf8 ("evaluation warning: " <> bytesToTextLossy s))
  other ->
    expectedFailure "a string" other

-- ---------------------------------------------------------------------------
-- Builtin implementations - graph traversal
-- ---------------------------------------------------------------------------

-- | Upstream's @prim_genericClosure@ (primops.cc at 2.36.0): the argument
-- is forced as a set and its start set as a list, each refused under a
-- line of its own when it is another type.  The start set is read and
-- forced first, and an empty one is the result before the operator is
-- looked up, which is then forced as a function under its line
-- (@forceFunction@, 'expectFunction').  Each attribute missing is refused
-- as @EvalState::getAttr@ refuses it ('missingAttr').
builtinGenericClosure :: (MonadEval m) => NixValue -> m NixValue
builtinGenericClosure (VAttrs attrs) = do
  startSetVal <- required "startSet" >>= force
  case startSetVal of
    VList cl ->
      listThunks cl >>= \case
        [] -> pure startSetVal
        items -> do
          operatorThunk <- required "operator"
          operatorVal <-
            addErrorTrace "while evaluating the 'operator' attribute passed as argument to builtins.genericClosure" $
              force operatorThunk >>= expectFunction
          closureLoop operatorVal (Seq.fromList items) noKeys [] >>= thunksList
    other -> addErrorTrace "while evaluating the 'startSet' attribute passed as argument to builtins.genericClosure" (expectedFailure "a list" other)
  where
    required name = attrSetLookup name attrs >>= maybe (missingAttr "in the attrset passed as argument to builtins.genericClosure" name) pure
builtinGenericClosure other =
  addErrorTrace "while evaluating the first argument passed to builtins.genericClosure" (expectedFailure "a set" other)

-- | The loop of upstream's genericClosure (primops.cc at 2.36.0) over
-- its work queue, a sequence so that an append costs the same however
-- long the queue is.  An element is forced and its key read
-- ('closureElement'), forced and added to the keys seen
-- ('insertClosureKey'); one whose key was among them is passed over, and
-- any other joins the result, the elements the operator makes of it
-- ('operatorElements') joining the queue.  The result holds the elements'
-- own cells, as upstream's holds their @Value@s.
closureLoop ::
  (MonadEval m) =>
  NixValue ->
  Seq Thunk ->
  OrderedKeys NixValue NixValue ->
  [Thunk] ->
  m [Thunk]
closureLoop _ Empty _ acc = pure (reverse acc)
closureLoop operator (cell :<| rest) seen acc = do
  (element, keyCell) <- closureElement cell
  key <- force keyCell
  insertClosureKey key element seen >>= \case
    Nothing -> closureLoop operator rest seen acc
    Just seenWithKey -> do
      made <- operatorElements operator element
      closureLoop operator (rest <> Seq.fromList made) seenWithKey (cell : acc)

-- | An action under a line of context that ends in an element, printed
-- once the action has failed, as upstream's @catch@ prints the element
-- where it adds the line and rethrows: what the action forced of the
-- element prints as its value, and an element that has none, its own
-- force having failed, as the printer prints such a cell ('printCell').
underElementLine :: (MonadEval m) => Text -> m Text -> m a -> m a
underElementLine lead shownElement = handleEvalFailure $ \failure -> do
  shown <- shownElement
  addErrorTrace (lead <> " " <> shown) failure

-- | An element of upstream's genericClosure forced as a set, with the
-- cell of its key.  The force's failure, an element that is not a set
-- and one without a key each come under a line printing the element's
-- cell; forcing the key is the caller's, since its failure comes under
-- none.  Upstream gives @EvalState::forceAttrs@ and
-- @EvalState::getAttr@ no line of their own here, so only the messages
-- are theirs ('expectedFailure', 'missingAttrMessage').
closureElement :: (MonadEval m) => Thunk -> m (NixValue, Thunk)
closureElement cell =
  underElementLine "in genericClosure element" (printCell PrintForError cell) $
    force cell >>= \case
      element@(VAttrs attrs) -> attrSetLookup "key" attrs >>= maybe (throwEvalError (missingAttrMessage "key")) (pure . (,) element)
      other -> expectedFailure "a set" other

-- | The elements the operator of upstream's genericClosure makes of an
-- element, each forced as the operator returns, before the next element
-- of the queue is looked at.  The call, a result that is not a list
-- (refused under a line of its own) and the force of each element all
-- come under a line printing the element the operator was called on.
operatorElements :: (MonadEval m) => NixValue -> NixValue -> m [Thunk]
operatorElements operator element =
  underElementLine "while calling operator on genericClosure element" (printValue PrintForError element) $
    applyValue operator element >>= \case
      VList made -> do
        cells <- listThunks made
        cells <$ mapM_ force cells
      other -> addErrorTrace "while evaluating the return value of the `operator` passed to builtins.genericClosure" (expectedFailure "a list" other)

-- | An element's key added to the keys seen, or 'Nothing' when a key
-- that orders the same is among them.  Upstream holds the keys in a
-- @std::map@ ordered by @CompareValues@ (primops.cc at 2.36.0), the
-- comparison of @builtins.lessThan@, so two keys it cannot order are
-- refused where an insertion compares them.  It catches that failure,
-- compares the key with each key seen, least first, and rethrows under
-- two lines: the element whose key it was adding, and the element of the
-- first key that comparison fails for.  Were no comparison to fail the
-- second time, it names the first element alone.  The elements are
-- printed once those comparisons are made, so what they forced of a key
-- prints as its value.
insertClosureKey :: (MonadEval m) => NixValue -> NixValue -> OrderedKeys NixValue NixValue -> m (Maybe (OrderedKeys NixValue NixValue))
insertClosureKey key element seen =
  handleEvalFailure
    ( \failure ->
        firstUnordered (keysInOrder seen) >>= \case
          Just other -> do
            shownOther <- printValue PrintForError other
            shown <- printValue PrintForError element
            addErrorTrace ("while comparing element " <> shown) (addErrorTrace ("with element " <> shownOther) failure)
          Nothing -> do
            shown <- printValue PrintForError element
            addErrorTrace ("while checking key of element " <> shown) failure
    )
    (insertKey ordersBelow key element seen)
  where
    ordersBelow = nixCompare force
    firstUnordered [] = pure Nothing
    firstUnordered ((otherKey, other) : rest) = do
      unordered <- evalFails (ordersBelow key otherKey)
      if unordered then pure (Just other) else firstUnordered rest

-- ---------------------------------------------------------------------------
-- IO builtins (delegate to MonadEval methods)
-- ---------------------------------------------------------------------------

-- | Upstream's @coerceToPath@ (eval.cc at 2.36.0), which every builtin
-- taking a path runs its argument through: the value is peeled
-- ('peelToStringOutPath'), a path left over is itself, and anything else
-- is coerced to a string without a copy, which must spell an absolute
-- path.  The string's bytes name a filesystem path, so they decode
-- strictly, the label naming the builtin if they cannot.  The context the
-- coercion gathers comes back with the path.
coerceToPathWithContext :: (MonadEval m) => Text -> NixValue -> m (Text, StringContext)
coerceToPathWithContext label value =
  peelToStringOutPath AnyResult force applyCell value $ \_ -> \case
    VPath p -> pure (p, emptyContext)
    peeled -> coerceToStringAsPath label peeled

-- | The last case of 'coerceToPathWithContext': the value coerced to a
-- string without a copy, which must spell an absolute path.
coerceToStringAsPath :: (MonadEval m) => Text -> NixValue -> m (Text, StringContext)
coerceToStringAsPath label val = do
  (bytes, ctx) <- coerceToString CoerceBasic force applyCell coercePathVerbatim (pure val)
  path <- absolutePathString =<< decodedText label bytes
  pure (path, ctx)

-- | Upstream's @realisePath@ (primops.cc), which every builtin that reads a
-- path runs its argument through: the path the argument coerces to, once the
-- store paths its context names are realised ('realiseContext'), which adds
-- the line of context @while realising the context of path \'...\'@ to a
-- failure.  A refusal is an evaluation error, which @builtins.tryEval@ does
-- not catch, as upstream's catches only an assertion (@prim_tryEval@ in
-- primops.cc).  A path value has no context and is read as it is.
realisePath :: (MonadEval m) => Text -> NixValue -> m Text
realisePath label val = do
  (path, ctx) <- coerceToPathWithContext label val
  unless (contextIsEmpty ctx) $
    addErrorTrace ("while realising the context of path '" <> path <> "'") (realisedOrRefused ctx)
  pure path

-- | Upstream's @addPath@ around the copy @builtins.path@ and
-- @builtins.filterSource@ make of a path, once their arguments are read
-- (primops.cc).  A path in the store given with context has its context
-- realised first, and the copy is handed the references recorded for the
-- store path it lies in ('storeReferences'), found as upstream finds it
-- ('toStorePath') and refused in its words when the component names no
-- store path.  A store path with none recorded, or whose query fails,
-- gives none, as upstream drops a failure of its query, and so does any
-- other path.  Any failure from there on, the realisation's, the
-- filter's and the copy's, carries the line of context
-- @while adding path \'...\'@.
addingPath :: (MonadEval m) => Text -> StringContext -> (Set.Set StorePath -> m a) -> m a
addingPath path ctx copy =
  addErrorTrace ("while adding path '" <> path <> "'") $ do
    refs <- case toStorePath path of
      Just located | not (contextIsEmpty ctx) -> do
        realisedOrRefused ctx
        sp <- either throwEvalError pure located
        fromRight Set.empty <$> storeReferences sp
      _ -> pure Set.empty
    copy refs

-- | Realise a context, failing with the refusal's message when it cannot
-- be.
realisedOrRefused :: (MonadEval m) => StringContext -> m ()
realisedOrRefused ctx = realiseContext ctx >>= either (throwRefusal contextRefusalMessage) pure

-- | Fail with a refusal as the function words it, under the lines of
-- context it carries ('contextRefusalTraces').  The refusal of a build
-- that failed ends the command with the status the build reports.
throwRefusal :: (MonadEval m) => (ContextRefusal -> Text) -> ContextRefusal -> m a
throwRefusal word refusal = foldr addErrorTrace thrown (contextRefusalTraces refusal)
  where
    thrown = case refusal of
      RealisationBuildFailed _ status -> throwEvalErrorWithStatus status (word refusal)
      _ -> throwEvalError (word refusal)

-- | Upstream @coerceToPath@'s rule for a string operand: it must spell an
-- absolute path, which is then canonicalized like any path value
-- (@rootPath(CanonPath(path))@).  A relative string is refused with
-- upstream's wording rather than read against the working directory,
-- which is also what keeps the access policy sound: the path checked is
-- the path opened.
absolutePathString :: (MonadEval m) => Text -> m Text
absolutePathString s
  | isAbsolutePath currentHost canonical = pure canonical
  | otherwise = throwEvalError ("string '" <> s <> "' doesn't represent an absolute path")
  where
    canonical = canonPathValue s

builtinImport :: (MonadEval m) => NixValue -> m NixValue
builtinImport val = importFile =<< realisePath "import" val

-- | The value @import@ gives a derivation the store holds, as upstream
-- makes it: @toDerivation@, the function that gives a derivation's first
-- output's set, applied to a set of the derivation's path, with its whole
-- closure as context, its @name@, the names of its @outputs@, and each
-- output's path, with that output as context.  A result that is not a set
-- is refused under upstream's line.
importedDerivationValue :: (MonadEval m) => Thunk -> Text -> StorePath -> Derivation -> m NixValue
importedDerivationValue toDerivation drvPathText drvStorePath drv = do
  let outputs = sortOn doName (drvOutputs drv)
      outputPath out =
        VStr (TE.encodeUtf8 (storePathToText defaultStoreDir (doPath out))) (StringContext (Set.singleton (SCDrvOutput drvStorePath (doName out))))
  drvPath <- evaluated (VStr (TE.encodeUtf8 drvPathText) (StringContext (Set.singleton (SCAllOutputs drvStorePath))))
  name <- evaluated (mkStrBytes (Map.findWithDefault "" "name" (drvEnv drv)))
  outputNames <- mapM (evaluated . mkStr . doName) outputs >>= thunksList >>= evaluated
  outputPaths <- mapM (\out -> (doName out,) <$> evaluated (outputPath out)) outputs
  set <- attrSetFromMap SetImportedDerivation (Map.fromList ([("drvPath", drvPath), ("name", name), ("outputs", outputNames)] ++ outputPaths))
  function <- force toDerivation
  applyValue function (VAttrs set) >>= \case
    result@(VAttrs _) -> pure result
    other -> addErrorTrace "while calling imported-drv-to-derivation.nix" (expectedFailure "a set" other)

builtinReadFile :: (MonadEval m) => NixValue -> m NixValue
builtinReadFile val = do
  p <- realisePath "builtins.readFile" val
  bytes <- readFileBytes p
  -- The value is the file's RAW BYTES, as upstream: no BOM stripping, no
  -- UTF-16 transcoding, no replacement characters (the auto-decode stays
  -- on the parser/import path only).  The only rejection is NUL, which a
  -- Nix string cannot represent upstream.
  when (BS.elem 0 bytes) $
    throwEvalError
      ("builtins.readFile: the contents of the file '" <> p <> "' cannot be represented as a Nix string")
  refs <- fileReferences p bytes
  pure (VStr bytes (StringContext (Set.map SCPlain refs)))

-- | The store paths a file's bytes name, as upstream's @prim_readFile@
-- finds them (primops.cc): of the references recorded for the store path
-- the file lies in, its symlinks resolved ('storeReferences'), those whose
-- hash part occurs in the bytes, which upstream's @PathRefScanSink@ scans
-- for.  A file outside the store names none, and so do bytes with no run
-- of nix-base32 characters as long as a hash part, which are not looked
-- further into.
fileReferences :: (MonadEval m) => Text -> BS.ByteString -> m (Set.Set StorePath)
fileReferences path bytes
  | not holdsHashRun = pure Set.empty
  | otherwise = do
      resolved <- resolveSymlinks path
      case parseStorePathPrefix defaultStoreDir resolved of
        Nothing -> pure Set.empty
        -- A path whose references the store cannot give has none, as
        -- upstream's readFile takes none when its query of the path's
        -- info fails, whatever the failure.
        Just sp -> either (const Set.empty) (Set.filter named) <$> storeReferences sp
  where
    named ref = TE.encodeUtf8 (spHash ref) `BS.isInfixOf` bytes
    holdsHashRun = hashRunIn bytes
    hashRunIn rest = case BC.span isNixBase32Char (BC.dropWhile (not . isNixBase32Char) rest) of
      (run, after)
        | BS.length run >= storePathHashLen -> True
        | BS.null after -> False
        | otherwise -> hashRunIn after

-- | @builtins.pathExists@.  Whether a directory is demanded is read off
-- the argument's spelling before coercion, as upstream's
-- @prim_pathExists@ reads it: a string ending in @/@ or @/.@, which
-- canonicalization would otherwise erase.
builtinPathExists :: (MonadEval m) => NixValue -> m NixValue
builtinPathExists val = do
  p <- realisePath "builtins.pathExists" val
  VBool <$> doesPathExist (existenceQuery val) p
  where
    existenceQuery (VStr s _)
      | BS.isSuffixOf "/" s || BS.isSuffixOf "/." s = ExistsAsDirectory
    existenceQuery _ = ExistsAsEntry

-- | @builtins.readDir@.  An entry the listing gives no type is bound to a
-- deferred @builtins.readFileType@ of its path, as @prim_readDir@ binds
-- it (primops.cc), so only forcing that entry fails, and it fails as
-- @readFileType@ does.  The path is the entry's under the directory with its
-- symlinks resolved, as @prim_readDir@ realises the directory before it reads
-- it, so the lstat @readFileType@ makes meets no symlink above the entry.
builtinReadDir :: (MonadEval m) => NixValue -> m NixValue
builtinReadDir val = do
  p <- realisePath "builtins.readDir" val
  entries <- readDirEntries p
  -- Resolved only when an entry needs it, so a listing that types every
  -- entry costs nothing more.
  dir <- if any (isNothing . snd) entries then resolveSymlinks p else pure p
  let untypedEntry name = evaluated (VPath (canonPathValue (dir <> "/" <> name))) >>= deferApply (VBuiltin Builtin.ReadFileType [])
      entryValue name = maybe (untypedEntry name) (evaluated . mkStr)
  values <- Map.traverseWithKey entryValue (Map.fromList entries)
  VAttrs <$> attrSetFromMap SetReadDir values

-- | A listed entry's type, or for an entry the listing gives no type, the
-- type an lstat of the entry reads, which fails as @builtins.readFileType@
-- fails on it.  Upstream's tree walks lstat every entry they visit (the
-- path filter's @callPathFilter@ in primops.cc, and @dumpPath@ in
-- archive.cc), so an entry the listing cannot type fails there.
entryFileType :: (MonadEval m) => Text -> Maybe Text -> m Text
entryFileType path = maybe (getFileType path) pure

-- ---------------------------------------------------------------------------
-- Builtin implementations - environment + paths
-- ---------------------------------------------------------------------------

builtinGetEnv :: (MonadEval m) => NixValue -> m NixValue
builtinGetEnv val = mkStrBytes <$> (getEnvVar =<< structuredStringValue RefuseContext val)

-- | Upstream's @prim_toPath@ returns the coerced path as a string, with
-- its context, not as a path value (primops.cc at 2.24.9).
builtinToPath :: (MonadEval m) => NixValue -> m NixValue
builtinToPath val = do
  (path, ctx) <- coerceToPathWithContext "builtins.toPath" val
  pure (VStr (TE.encodeUtf8 path) ctx)

-- ---------------------------------------------------------------------------
-- Builtin implementations - store path operations
-- ---------------------------------------------------------------------------

builtinPlaceholder :: (MonadEval m) => NixValue -> m NixValue
builtinPlaceholder val = do
  name <- decodedText "builtins.placeholder" =<< structuredStringValue RefuseContext val
  pure (mkStr (hashPlaceholder name))

-- | Refused under @pure-eval@ before the argument is forced, as upstream
-- Nix refuses it: a dependency on a store path that merely exists is
-- ambient state.
builtinStorePath :: (MonadEval m) => BuiltinArg -> m NixValue
builtinStorePath arg = do
  policy <- evalPolicy
  if epPureEval policy
    then throwEvalError "'builtins.storePath' is not allowed in pure evaluation mode"
    else do
      (path, context) <- coerceToPathWithContext "builtins.storePath" =<< argValue arg
      validateStorePath context =<< resolvedUnlessStorePath path
  where
    -- prim_storePath in primops.cc resolves the path's symlinks unless the
    -- path is itself a store path, a link directly in the store, so a link
    -- outside the store into it names its target.
    resolvedUnlessStorePath path
      | isBareStorePath path = pure path
      | otherwise = resolveSymlinks path
    isBareStorePath path = case T.stripPrefix storeDirPrefix path of
      Just base -> not (T.any (== '/') base) && isJust (parseStorePathBaseName base)
      Nothing -> False

-- | @builtins.storePath@ - mark an already-in-store path as such.  Upstream
-- returns a STRING carrying the argument's context with an Opaque (SCPlain)
-- entry for the enclosing store path added, NOT a bare path: a string
-- coerces to itself, so a derivation naming it depends on that store path
-- and on whatever the argument depended on, where a path value is copied
-- to the store again under its base name (@prim_storePath@ and the
-- documentation of @primop_storePath@ in primops.cc).
--
-- A path outside the store is upstream's @isInStore@ refusal; one inside
-- it whose component is no store path is its @StorePath@ constructor's
-- ('toStorePath').  The store path is then made valid unless the store
-- is read-only ('ensureStorePath'), as upstream ensures it.
validateStorePath :: (MonadEval m) => StringContext -> Text -> m NixValue
validateStorePath context p = case toStorePath p of
  Just located -> either throwEvalError (\sp -> VStr (TE.encodeUtf8 p) (context <> plainContext sp) <$ ensureStorePath sp) located
  Nothing -> throwEvalError ("path '" <> p <> "' is not in the Nix store")

-- | The store path a path lies in, as upstream's @isInStore@ and
-- @toStorePath@ find it (store-dir-config.cc): for a path below the store
-- directory, the first component there, refused as upstream's @StorePath@
-- constructor refuses it when it names no store path
-- ('storePathFromBaseName'); 'Nothing' for any other path.
toStorePath :: Text -> Maybe (Either Text StorePath)
toStorePath p = case T.stripPrefix storeDirPrefix p of
  Just rest | not (T.null rest) -> Just (storePathFromBaseName (T.takeWhile (/= '/') rest))
  _ -> Nothing

-- ---------------------------------------------------------------------------
-- Builtin implementations - Nix search path
-- ---------------------------------------------------------------------------

-- | Every entry is read before the looked-up name is forced, as upstream
-- Nix reads them, so an entry's failure comes ahead of a name's.
builtinFindFile :: (MonadEval m) => NixValue -> BuiltinArg -> m NixValue
builtinFindFile (VList cl) nameArg = do
  entries <- listThunks cl >>= mapM forceSearchEntry
  name <- argValue nameArg >>= structuredStringValue RefuseContext
  VPath <$> findFirst entries name
builtinFindFile other _ = expectedFailure "a list" other

-- | The path a name is found at in a search path's entries, failing as a
-- @\<name\>@ lookup does: upstream's @EvalState::findFile@, which both the
-- builtin and a command line's @\<name\>@ argument call (eval.cc, and
-- @lookupFileArg@ in common-eval-args.cc).
findInSearchPath :: (MonadEval m) => [Thunk] -> BS.ByteString -> m Text
findInSearchPath entryThunks name = mapM forceSearchEntry entryThunks >>= (`findFirst` name)

-- | Extract {prefix, path} from a search path entry thunk, as the bytes
-- the entry holds, read as upstream reads one: a set, whose @prefix@ is a
-- string without context, empty when it is absent, and whose @path@ is
-- coerced to a string without a copy, its context realised.  Upstream
-- keeps both as byte strings, so an entry whose prefix or path has no
-- UTF-8 reading is still an entry, and one that names something else does
-- not stop the lookup.
forceSearchEntry :: (MonadEval m) => Thunk -> m (BS.ByteString, BS.ByteString)
forceSearchEntry thunk =
  force thunk >>= \case
    VAttrs attrs -> do
      prefix <- attrSetLookup "prefix" attrs >>= maybe (pure BS.empty) (force >=> structuredStringValue RefuseContext)
      pathThunk <- attrSetLookup "path" attrs >>= maybe (missingAttr "in an element of the __nixPath" "path") pure
      (path, ctx) <- coerceToString CoerceBasic force applyCell coercePathVerbatim (force pathThunk)
      realiseSearchEntry path ctx
      pure (prefix, path)
    other -> expectedFailure "a set" other

-- | Realise the context of a search path entry's path before its lookup,
-- as upstream's @builtins.findFile@ realises it, naming the entry when a
-- path its context names is not valid (@prim_findFile@ in primops.cc).
realiseSearchEntry :: (MonadEval m) => BS.ByteString -> StringContext -> m ()
realiseSearchEntry path ctx =
  unless (contextIsEmpty ctx) $
    realiseContext ctx >>= either (throwRefusal (findFileRefusalMessage (bytesToTextLossy path))) pure

-- | A lookup that matched no entry.  A CATCHABLE error (upstream raises
-- ThrownError here): nixpkgs' impure.nix wraps @\<nixpkgs-overlays\>@ in
-- @tryEval@ and relies on catching the miss.  The wording is upstream's
-- @findFile@: under @pure-eval@ the search path is empty by construction,
-- and the message says so instead of pointing at @NIX_PATH@.
searchPathMiss :: (MonadEval m) => Text -> m a
searchPathMiss name = do
  policy <- evalPolicy
  throwCatchableError $
    if epPureEval policy
      then "cannot look up '<" <> name <> ">' in pure evaluation mode (use '--impure' to override)"
      else "file '" <> name <> "' was not found in the Nix search path (add it using $NIX_PATH or -I)"

-- | Iterate search path entries, checking for a match, as upstream's
-- @findFile@ does (eval.cc).  A matching entry's path is resolved before
-- anything below it is looked for ('resolveSearchPathEntry'): made
-- absolute against the working directory, or passed over, with
-- upstream's warning, when it names nothing.  The candidate below it is
-- the rest of the name read from the entry's root ('pathBelow'), and what
-- is found there is the candidate with every symlink followed, refused
-- when the policy refuses it ('searchPathCandidate').
--
-- After every entry, a name below @nix/@ is the bundled expressions' file
-- ('corepkgsDir'), as upstream gives its built-in corepkgs' file, without
-- looking for it and with the rest of the name read from their root; any
-- other name is a miss, 'searchPathMiss'.  Upstream's corepkgs are in
-- memory, so a path in them prints as @\<nix/...\>@; these are files, so
-- the lookup gives the file's path.
--
-- A candidate is a path value's text, so one with no UTF-8 reading is an
-- error where upstream would probe the bytes; a lossy spelling would
-- probe a different file.
findFirst :: (MonadEval m) => [(BS.ByteString, BS.ByteString)] -> BS.ByteString -> m Text
findFirst [] name
  | Just below <- BS.stripPrefix "nix/" name = corepkgsDir >>= maybe (searchPathMiss (bytesToTextLossy name)) (`pathBelow` below)
  | otherwise = searchPathMiss (bytesToTextLossy name)
findFirst ((prefix, path) : rest) name = case searchPathSuffix prefix name of
  Nothing -> findFirst rest name
  Just suffix ->
    resolveSearchPathEntry path >>= \case
      Nothing -> findFirst rest name
      Just root -> pathBelow root suffix >>= searchPathCandidate >>= maybe (findFirst rest name) pure

-- | A path below a directory, given the bytes of both: the rest read as a
-- canonical path from the directory, as upstream reads a name below its
-- corepkgs' root and, from 2.34.9, below a search path entry's
-- (@CanonPath@ in eval.cc), so a @..@ in it never climbs out.
pathBelow :: (MonadEval m) => BS.ByteString -> BS.ByteString -> m Text
pathBelow dir below = do
  dirText <- decodedText "builtins.findFile" dir
  belowText <- decodedText "builtins.findFile" below
  pure (canonPathValue (dirText <> canonPath ("/" <> belowText)))

-- | The flake reference a @flake:@ search path entry names, read as
-- upstream's lookup path hook for the scheme reads it (common-eval-args.cc
-- in libcmd at 2.36.0): the @flakes@ feature is required, then the rest
-- of the entry is a flake reference ('parseFlakeRef') that may name a
-- file.
parseFlakeEntry :: (MonadEval m) => BS.ByteString -> m FlakeRef
parseFlakeEntry ref = do
  policy <- evalPolicy
  either throwEvalError pure (requireFeature flakesFeature (epExperimentalFeatures policy))
  inputStep (\ctx -> parseFlakeRef ctx AllowFile ref)

-- | The part of a looked-up name below a search path prefix that names
-- it, compared byte for byte: upstream's
-- @LookupPath::Prefix::suffixIfPotentialMatch@ (src/libexpr/search-path.cc
-- at Nix 2.24.9).  An empty prefix names every lookup.
searchPathSuffix :: BS.ByteString -> BS.ByteString -> Maybe BS.ByteString
searchPathSuffix prefix name
  | BS.null prefix = Just name
  | prefix == name = Just BS.empty
  | otherwise = BS.stripPrefix (prefix <> "/") name

-- ---------------------------------------------------------------------------
-- Builtin implementations - store file creation
-- ---------------------------------------------------------------------------

-- | Upstream reads the name with @forceStringNoCtx@ before it forces the
-- contents (@prim_toFile@ in primops.cc).
builtinToFile :: (MonadEval m) => NixValue -> BuiltinArg -> m NixValue
builtinToFile nameVal contentsArg = do
  name <- structuredStringValue RefuseContext nameVal
  argValue contentsArg >>= \case
    VStr contents ctx -> do
      fileName <- decodedText "builtins.toFile" name
      refs <- toFileRefs fileName ctx
      -- The contents are stored (and hashed) as their raw bytes.
      storePath <- writeToStore fileName contents refs
      -- Upstream returns a STRING whose context is the new path itself; the
      -- refs travel through the store path computation, not the eval context.
      let selfContext = maybe emptyContext plainContext (parseStorePath defaultStoreDir storePath)
      pure (VStr (TE.encodeUtf8 storePath) selfContext)
    other -> expectedFailure "a string" other

-- | The store-path references a toFile output named so may carry: the
-- contents' plain-path context, in sorted order.  A derivation or
-- derivation-output reference is an error, as upstream makes it one, in
-- upstream's words, which name the file and the first such reference in
-- upstream's order of a context.
toFileRefs :: (MonadEval m) => Text -> StringContext -> m [StorePath]
toFileRefs fileName ctx = case [element | element <- inUpstreamOrder ctx, not (isPlain element)] of
  [] -> pure [sp | SCPlain sp <- Set.toAscList (unStringContext ctx)]
  element : _ ->
    throwEvalError ("files created by builtins.toFile may not reference derivations, but " <> fileName <> " references " <> encodedElement element)
  where
    isPlain element = case element of
      SCPlain _ -> True
      SCDrvOutput _ _ -> False
      SCAllOutputs _ -> False

-- ---------------------------------------------------------------------------
-- Builtin implementations - scoped import
-- ---------------------------------------------------------------------------

-- | Upstream's @import@ helper behind @scopedImport@ realises the path
-- before it forces the scope (primops.cc at 2.24.9), so the scope is
-- taken unforced.
builtinScopedImport :: (MonadEval m) => BuiltinArg -> NixValue -> m NixValue
builtinScopedImport scopeArg pathVal = do
  p <- realisePath "builtins.scopedImport" pathVal
  scopedImportFile readScope p
  where
    readScope =
      argValue scopeArg >>= \case
        VAttrs attrs -> pure attrs
        other -> expectedFailure "a set" other

-- ---------------------------------------------------------------------------
-- Builtin implementations - flake references
-- ---------------------------------------------------------------------------

-- | Upstream's @builtins.parseFlakeRef@ (flake-primops.cc at 2.36.0): a
-- flake reference, a string with no context, read as a reference with no
-- fragment and no base directory, and its attributes as a set.  An
-- integer attribute past the Nix integer range wraps, as upstream's
-- @mkInt@ of an unsigned one does.
builtinParseFlakeRef :: (MonadEval m) => NixValue -> m NixValue
builtinParseFlakeRef val = do
  ref <- addErrorTrace "while evaluating the argument passed to builtins.parseFlakeRef" (structuredStringValue RefuseContext val)
  attrs <- inputStep (\ctx -> flakeRefAttrs <$> parseFlakeRef ctx RequireTree ref)
  valuesSet SetParseFlakeRef (Map.map attrValue attrs)
  where
    attrValue attr = case attr of
      AttrString s -> mkStrBytes s
      AttrInt n -> VInt (fromIntegral n)
      AttrBool b -> VBool b

-- | Upstream's @builtins.flakeRefToString@: a set's attributes, forced
-- and checked in the set's order, each an integer that is not negative, a
-- Boolean or a string whatever its context, read as a flake reference's
-- attributes and written back as its URL.
builtinFlakeRefToString :: (MonadEval m) => NixValue -> m NixValue
builtinFlakeRefToString (VAttrs set) = do
  attrs <- attrSetFoldM collect Map.empty set
  mkStrBytes <$> inputStep (\ctx -> flakeRefFromAttrs ctx attrs >>= flakeRefToString ctx)
  where
    collect acc name entry = do
      let attrName = symbolText name
      value <- force (entryThunk entry)
      attr <- case value of
        VInt n
          | n < 0 -> throwEvalError ("negative value given for flake ref attr " <> attrName <> ": " <> T.pack (show n))
          | otherwise -> pure (AttrInt (fromIntegral n))
        VBool b -> pure (AttrBool b)
        VStr s _ -> pure (AttrString s)
        other -> throwEvalError ("flake reference attribute sets may only contain integers, Booleans, and strings, but attribute '" <> attrName <> "' is " <> typeName other)
      pure (Map.insert attrName attr acc)
builtinFlakeRefToString other =
  addErrorTrace "while evaluating the argument passed to builtins.flakeRefToString" (expectedFailure "a set" other)

-- | Run a reading of fetcher inputs or flake references under the
-- session's experimental features and the host's path rules, giving its
-- warnings as upstream gives them and failing with its refusal.
inputStep :: (MonadEval m) => (InputContext -> Checked a) -> m a
inputStep step = do
  policy <- evalPolicy
  let (result, warnings) = runChecked (step (InputContext (epExperimentalFeatures policy) hostPathRules))
  mapM_ warnMessage warnings
  either throwEvalError pure result

-- ---------------------------------------------------------------------------
-- Builtin implementations - network fetchers
-- ---------------------------------------------------------------------------

-- | @builtins.fetchurl@: its argument read and checked as upstream's
-- @fetch@ reads and checks it ('fetchRequest'), then the file fetched.
builtinFetchurl :: (MonadEval m) => NixValue -> m NixValue
builtinFetchurl arg = do
  (url, pin, name) <- fetchRequest "fetchurl" "" id arg
  fetchUrlSimple url pin name

-- | @builtins.fetchTarball@: its argument read and checked as
-- @fetchurl@'s is, a @channel:@ URL resolved ('resolvePseudoUrl') and its
-- store name @source@ unless one is given, then the tree fetched and
-- unpacked.
builtinFetchTarball :: (MonadEval m) => NixValue -> m NixValue
builtinFetchTarball arg = do
  (url, pin, name) <- fetchRequest "fetchTarball" tarballSourceName resolvePseudoUrl arg
  fetchAndExtractTarball url pin name

-- | Upstream's default store name for fetched source trees.
tarballSourceName :: Text
tarballSourceName = "source"

-- | Upstream's @fetch@ (fetchTree.cc) up to its early exit, for the
-- fetcher named first, whose own store name is the second, and which
-- resolves the URL it reads with the third: a set's attributes read in
-- symbol order ('readFetchAttribute') and a URL required of them, or any
-- other argument read as the URL; the URL resolved; the URI gate; the
-- store name, the one given or else the fetcher's own, or the URL's base
-- name when that is empty, refused in upstream's words, which say how the
-- argument was given, when no store path may have it; and pure mode's
-- hash requirement.  Gives the URL, the pin and the name.
fetchRequest :: (MonadEval m) => Text -> Text -> (Text -> Text) -> NixValue -> m (Text, Maybe BS.ByteString, Text)
fetchRequest who own resolve arg = do
  args <- case arg of
    VAttrs attrs -> attrSetFoldM (readFetchAttribute who) noFetchArguments attrs
    other -> (\url -> noFetchArguments {faUrl = Just url}) <$> fetchString who "the url we should fetch" (pure other)
  url <- maybe (throwEvalError "'url' argument required") (pure . resolve) (faUrl args)
  checkUri url
  let name = case fromMaybe own (faName args) of
        "" -> urlBaseName url
        given -> given
      advice
        | isJust (faName args) = "Please change the value for the 'name' attribute passed to '" <> who <> "', so that it can create a valid store path."
        | VAttrs _ <- arg = "Please add a valid 'name' attribute to the argument for '" <> who <> "', so that it can create a valid store path."
        | otherwise = "Please pass an attribute set with 'url' and 'name' attributes to '" <> who <> "',  so that it can create a valid store path."
  case checkStorePathName name of
    Left err -> throwEvalError ("invalid store path name when fetching URL '" <> url <> "': " <> storePathNameUpstreamText err <> ". " <> advice)
    Right () -> pure ()
  requireFetchPin who (faPin args)
  pure (url, faPin args, name)

-- | What upstream's @fetch@ has read of a set of arguments
-- (fetchTree.cc): the URL, the pin and the name, each once its
-- attribute is read.
data FetchArguments = FetchArguments
  { faUrl :: !(Maybe Text),
    faPin :: !(Maybe BS.ByteString),
    faName :: !(Maybe Text)
  }

-- | The arguments before any is read.
noFetchArguments :: FetchArguments
noFetchArguments = FetchArguments Nothing Nothing Nothing

-- | One attribute of a set given to @fetchurl@ or @fetchTarball@, read
-- at its turn as upstream's @fetch@ reads it (fetchTree.cc): @url@,
-- @sha256@ and @name@ each a string with no context, the pin decoded as
-- it is read, and any other name refused.
readFetchAttribute :: (MonadEval m) => Text -> FetchArguments -> Symbol -> AttrEntry -> m FetchArguments
readFetchAttribute who args name entry = case symbolText name of
  "url" -> (\url -> args {faUrl = Just url}) <$> string "the url we should fetch"
  "sha256" -> (\pin -> args {faPin = Just pin}) <$> (decodeSha256Pin =<< string "the sha256 of the content we should fetch")
  "name" -> (\named -> args {faName = Just named}) <$> string "the name of the content we should fetch"
  key -> throwEvalError ("unsupported argument '" <> key <> "' to '" <> who <> "'")
  where
    string what = fetchString who what (force (entryThunk entry))

-- | A string upstream's @fetch@ reads with @forceStringNoCtx@
-- (fetchTree.cc): forced, and refused unless it is a string with no
-- context, under the line of context saying what it is.
fetchString :: (MonadEval m) => Text -> Text -> m NixValue -> m Text
fetchString who what value =
  addErrorTrace ("while evaluating " <> what) (value >>= structuredStringValue RefuseContext)
    >>= decodedText ("builtins." <> who)

-- | @builtins.fetchTarball@ once 'fetchRequest' has read and checked its
-- argument: the path a pin names when the store holds it already; else
-- a @tarball@ input of the URL, the name and the pin as its @narHash@,
-- fetched and unpacked as upstream unpacks one, with its NAR held to the
-- pin before anything is written.  A failure of the fetch carries a line
-- naming the input, as upstream's does.
fetchAndExtractTarball :: (MonadEval m) => Text -> Maybe BS.ByteString -> Text -> m NixValue
fetchAndExtractTarball url pin name = do
  held <- heldPinnedPath name NarIngestion Set.empty pin
  maybe (fetchTarballInput url pin name) (pure . storePathString) held

-- | The fetch of 'fetchAndExtractTarball', for a tarball the store does
-- not hold already.  Upstream names the input by its URL, as its parser
-- reads and writes it, with the pin as a parameter, before it fetches
-- anything, so a URL the parser refuses is refused there, in the
-- parser's words and under no line, the line that would name the input
-- being written by the parser too ('tarballUrl').
fetchTarballInput :: (MonadEval m) => Text -> Maybe BS.ByteString -> Text -> m NixValue
fetchTarballInput url pin name = do
  parsed <- inputStep (const (tarballUrl url))
  let shown = bytesToTextLossy (tarballInputUrl (TE.encodeUtf8 . sri <$> pin) parsed)
      inputLine = fetchingInput shown
      mismatch expected got =
        "NAR hash mismatch in input '" <> shown <> "', expected '" <> sri expected <> "' but got '" <> sri got <> "'"
  fetched <- fetchArchiveToStore parsed name ((\expected -> (expected, mismatch expected)) <$> pin)
  case fetched of
    Right storePath -> pure (storePathString storePath)
    Left (FetchFailure traces message) -> foldr addErrorTrace (throwEvalError message) (inputLine : traces)
  where
    sri digest = "sha256-" <> bytesToBase64 digest

-- | Transports 'builtinFetchGit' accepts.  Also spelled into the
-- clone's @protocol.*.allow@ config, so git enforces the same set
-- internally.
allowedGitSchemes :: [Text]
allowedGitSchemes = ["http", "https", "ssh", "git", "file"]

-- | Validate a git input's URL, as 'Url.fetchGitUrl' and the input make
-- it, before anything spawns: its scheme must be one of
-- 'allowedGitSchemes', and but for @file@, whose URL may name a relative
-- path, @\/\/@ must follow its colon.  git's transport-helper syntax
-- (@\<helper\>::\<address\>@) makes the helper's name a command git
-- runs as the transport (@ext::@ runs a shell command), and it parses as
-- a URL whose scheme is the helper's name, as @http::x@ or
-- @ext::file:\/\/\/x@ do, so it is refused here, named by what precedes its
-- address.  Left carries the eval-error text.
checkGitUrl :: Text -> Either Text Text
checkGitUrl url
  | T.toLower scheme == "file" = Right url
  | T.toLower scheme `elem` allowedGitSchemes, "//" `T.isPrefixOf` T.drop 1 afterScheme = Right url
  | otherwise = Left ("builtins.fetchGit: transport '" <> transport <> "' is not allowed in url: " <> url)
  where
    (scheme, afterScheme) = T.breakOn ":" url
    transport = case T.breakOn "://" url of
      (beforeAddress, rest) | not (T.null rest) -> beforeAddress
      _ -> scheme

-- | What @git fetch@ asks for when the caller pinned no @ref@: the
-- remote's default branch.
defaultFetchRef :: Text
defaultFetchRef = "HEAD"

-- | What @git checkout@ resolves when the caller pinned no @rev@: the
-- tip of whatever the fetch just brought down.
fetchHeadRef :: Text
fetchHeadRef = "FETCH_HEAD"

-- | Validate a @ref@ against upstream's @refRegexS@
-- (@[a-zA-Z0-9\@][a-zA-Z0-9_.\/\@+-]*@, 'matchesRefRegex').  The leading
-- class excludes @-@, and that is the load-bearing part: git parses
-- options after the remote name, so a @ref@ of @--upload-pack=\<cmd\>@
-- names the command git runs as the transport.  Left carries the
-- eval-error text.
checkGitRef :: Text -> Either Text Text
checkGitRef ref
  | matchesRefRegex (TE.encodeUtf8 ref) = Right ref
  | otherwise = Left ("builtins.fetchGit: ref is not a valid git ref name: " <> ref)

-- | The object ID git is handed for an input's revision, the algorithm
-- and the digest 'inputRev' read of it: the digest in hex, when the
-- algorithm is one Git has.  Upstream reads a revision as a hash in any
-- spelling and refuses one that is neither SHA-1 nor SHA-256 before
-- anything else as the fetch starts (@checkHashAlgorithm@, the first
-- statement of @getRepoInfo@ in git.cc at 2.36.0).  So what reaches git
-- is the hex of a whole digest, never a tag, an abbreviated prefix or a
-- word with a leading @-@: a \"pinned\" fetch that still resolves through
-- git's DWIM rules is not pinned.  Left carries the eval-error text.
checkGitRev :: (Text, BS.ByteString) -> Either Text Text
checkGitRev (algo, digest)
  | algo `elem` gitHashAlgos = Right hex
  | otherwise = Left ("Hash '" <> algo <> ":" <> hex <> "' is not supported by Git. Supported types are sha1 and sha256.")
  where
    hex = bytesToHexText digest

-- | The hash algorithms Git names its objects by.
gitHashAlgos :: [Text]
gitHashAlgos = ["sha1", "sha256"]

-- | @-c@ config pinning the clone to 'allowedGitSchemes': every
-- transport defaults to never, each allowed scheme is re-enabled.  This
-- enforces what URL validation cannot see up front - a helper reached
-- indirectly, or a @remote-\<helper\>@ binary on PATH.
gitTransportConfig :: [Text]
gitTransportConfig =
  [ "-c",
    "protocol.allow=never",
    -- Keep checkout bytes platform-independent: no CRLF rewriting.
    "-c",
    "core.autocrlf=false",
    "-c",
    "core.eol=lf",
    -- Fail loudly rather than hash a symlink as a plain file (Git for
    -- Windows' fallback when it can't create real symlinks).
    "-c",
    "core.symlinks=true"
  ]
    ++ concat [["-c", "protocol." <> scheme <> ".allow=always"] | scheme <- allowedGitSchemes]

-- | What nova-nix's fetch reads of a git input ('fetchGitArgs'): the
-- input's URL as @fixGitURL@ makes it, the store name, the ref, the
-- revision in the hex git is handed, the three flags, the declared NAR
-- hash in SRI, and the commit's @lastModified@ and @revCount@ where the
-- input gives them ('givenFacts').  A record rather than positional
-- threading: ten independent knobs invite transposition, and the names
-- keep every site readable.
data FetchGitArgs = FetchGitArgs
  { fgaUrl :: !Text,
    fgaName :: !Text,
    fgaRef :: !(Maybe Text),
    fgaRev :: !(Maybe Text),
    fgaSubmodules :: !Bool,
    fgaShallow :: !Bool,
    fgaAllRefs :: !Bool,
    fgaNarHash :: !(Maybe Text),
    fgaLastModified :: !(Maybe Integer),
    fgaRevCount :: !(Maybe Integer)
  }

-- | The attributes @builtins.fetchGit@ implements, @__final@ among them,
-- refused when true as upstream refuses it.  Anything outside the set is
-- refused rather than dropped, since an ignored attribute is exactly how
-- an unhonored pin stays invisible.
fetchGitSupportedAttrs :: [Text]
fetchGitSupportedAttrs = ["url", "name", "ref", "rev", "submodules", "shallow", "allRefs", "narHash", "exportIgnore", "lastModified", "revCount", "__final"]

-- | A set is read for its attributes, and any other argument is the URL,
-- coerced as upstream's @fetchTree@ coerces it (fetchTree.cc at 2.36.0):
-- without a copy, so a path names the repository where it is, and under
-- upstream's line of context.  Either way the input is read from what is
-- collected ('fetchGitInput').
builtinFetchGit :: (MonadEval m) => NixValue -> m NixValue
builtinFetchGit (VAttrs attrs) = fetchGitAttrs attrs
builtinFetchGit other = do
  (url, _) <- addErrorTrace "while evaluating the first argument passed to 'fetchGit'" (coerceToString CoerceBasic force applyCell coercePathVerbatim (pure other))
  gitUrl <- gitUrlAttribute hostPathRules url
  fetchGitInput (Map.singleton "url" (AttrString gitUrl))

-- | @builtins.fetchGit@ given a set of attributes, read as upstream's
-- @fetchTree@ reads one (fetchTree.cc at 2.36.0): a @type@ is refused,
-- and each value is collected in symbol order into the input's
-- attributes ('collectFetchGitArgument').
fetchGitAttrs :: (MonadEval m) => AttrSet -> m NixValue
fetchGitAttrs attrs = do
  typed <- isJust <$> attrSetLookup "type" attrs
  when typed (throwEvalError "unexpected argument 'type'")
  attrSetFoldM collectFetchGitArgument Map.empty attrs >>= fetchGitInput

-- | One argument of @fetchGit@, collected into the input's attributes as
-- upstream's @fetchTree@ collects each (fetchTree.cc at 2.36.0): forced;
-- a string or a path as its text, without a copy, the URL as
-- 'gitUrlAttribute' makes it; a Boolean; an integer that is not negative;
-- and @publicKeys@, which takes any value JSON can hold, as its JSON,
-- only under the @verified-fetches@ feature.
collectFetchGitArgument :: (MonadEval m) => Attrs -> Symbol -> AttrEntry -> m Attrs
collectFetchGitArgument collected symbol entry = do
  value <- force (entryThunk entry)
  attr <- case value of
    VStr {} -> textual value
    VPath {} -> textual value
    VBool b -> pure (AttrBool b)
    VInt n
      | n < 0 -> throwEvalError ("negative value given for 'fetchGit' argument '" <> name <> "': " <> T.pack (show n))
      | otherwise -> pure (AttrInt (fromIntegral n))
    other
      | name == "publicKeys" -> do
          policy <- evalPolicy
          either throwEvalError pure (requireFeature verifiedFetchesFeature (epExperimentalFeatures policy))
          AttrString . renderJson . fst <$> valueToJSON (pure other)
      | otherwise -> throwEvalError ("argument '" <> name <> "' to 'fetchGit' is " <> typeName other <> " while a string, Boolean or integer is expected")
  pure (Map.insert name attr collected)
  where
    name = symbolText symbol
    textual value = do
      (text, _) <- coerceToString CoerceBasic force applyCell coercePathVerbatim (pure value)
      AttrString <$> if name == "url" then gitUrlAttribute hostPathRules text else pure text

-- | The @url@ attribute @fetchTree@ collects for @fetchGit@ from a URL or
-- a path under the path rules given (fetchTree.cc): the URL @fixGitURL@
-- makes, as @builtins.fetchGit@ reads it ('Url.fetchGitUrl').  A rooted
-- path with no drive is first named on the drive the evaluator reads it
-- on ('qualifyPath'), as a path is wherever it reaches the file system.
gitUrlAttribute :: (MonadEval m) => PathRules -> BS.ByteString -> m BS.ByteString
gitUrlAttribute rules url = do
  qualified <- qualifyPath =<< decodedText "builtins.fetchGit" url
  inputStep (const (renderUrl <$> Url.fetchGitUrl rules (TE.encodeUtf8 qualified)))

-- | @builtins.fetchGit@ once its argument is collected into attributes
-- (fetchTree.cc): @exportIgnore@ set as @fetchGit@ sets it
-- ('withExportIgnore'), and the input read from them as the git scheme
-- reads one ('inputFromAttrs') and fetched ('fetchGit').
fetchGitInput :: (MonadEval m) => Attrs -> m NixValue
fetchGitInput given = do
  input <- inputStep (\ctx -> withExportIgnore given >>= inputFromAttrs ctx . Map.insert "type" (AttrString "git"))
  fetchGit (Map.keys given) input

-- | @fetchGit@'s own default (fetchTree.cc): @exportIgnore@ on, unless
-- it is given or submodules are asked for.
withExportIgnore :: Attrs -> Checked Attrs
withExportIgnore attrs
  | Map.member "exportIgnore" attrs = pure attrs
  | otherwise = do
      submodules <- maybeBoolAttr "submodules" attrs
      pure (if submodules == Just True then attrs else Map.insert "exportIgnore" (AttrBool True) attrs)

-- | A git input fetched as upstream's @fetchTree@ fetches one
-- (fetchTree.cc at 2.36.0), named by its URL ('inputUrlText'): in pure
-- mode one that is not locked is refused, or fetched with a warning when a
-- NAR hash checks it; the URL passes the URI gate; and one that says it
-- is final is refused ('refuseFinalInput').  Then the fetch starts,
-- under upstream's line naming the input (@Input::getAccessor@ in
-- fetchers.cc): the revision is refused first when its algorithm is not
-- one Git has ('checkGitRev'), as upstream's fetch begins with that
-- check, and then @exportIgnore@ asked for with @submodules@; a name the
-- call gave that nova-nix does not implement is refused, under no line;
-- the NAR hash is read under the line; then the rest of what the fetch
-- reads ('fetchGitArgs'), and the revision is fetched
-- ('fetchGitRevision').
fetchGit :: (MonadEval m) => [Text] -> Input -> m NixValue
fetchGit given input = do
  policy <- evalPolicy
  when (epPureEval policy) $ do
    -- Locked is a revision that is not the null one (the git scheme's
    -- isLocked at 2.36.0).
    rev <- inputFeatureAttr inputRev input
    unless (maybe False (not . isNullRev) rev) $ do
      narHash <- inputFeatureAttr inputNarHash input
      shown <- inputUrlText input
      if isJust narHash
        then warnMessage ("Input '" <> shown <> "' is unlocked (e.g. lacks a Git revision) but is checked by NAR hash. This is not reproducible and will break after garbage collection or when shared.")
        else throwEvalError ("in pure evaluation mode, 'fetchGit' doesn't fetch unlocked input '" <> shown <> "'")
  checkUri =<< inputUrlText input
  inputStep (`refuseFinalInput` input)
  shown <- inputUrlText input
  rev <- addErrorTrace (fetchingInput shown) (inputFeatureAttr inputRev input >>= traverse (either throwEvalError pure . checkGitRev))
  -- Upstream has no rule for whether a repository's export-ignore
  -- entries reach into its submodules, so it refuses the two together.
  exportIgnore <- inputAttr (maybeBoolAttr "exportIgnore") input
  submodules <- inputAttr (maybeBoolAttr "submodules") input
  when (exportIgnore == Just True && submodules == Just True) $
    addErrorTrace (fetchingInput shown) (throwEvalError "exportIgnore and submodules are not supported together yet")
  case filter (`notElem` fetchGitSupportedAttrs) given of
    unimplemented : _ -> throwEvalError ("builtins.fetchGit: nova-nix does not implement the git attribute '" <> unimplemented <> "'")
    [] -> pure ()
  narHash <- addErrorTrace (fetchingInput shown) (inputFeatureAttr inputNarHash input >>= traverse (decodedText "builtins.fetchGit"))
  fetchGitArgs rev narHash input >>= fetchGitRevision shown

-- | What an input's attributes give under a reader of them.
inputAttr :: (MonadEval m) => (Attrs -> Checked a) -> Input -> m a
inputAttr reader = inputFeatureAttr (const reader)

-- | 'inputAttr' for a reader that words what it refuses under the
-- session's experimental features.
inputFeatureAttr :: (MonadEval m) => (FeatureSet -> Attrs -> Checked a) -> Input -> m a
inputFeatureAttr reader input = inputStep (\ctx -> reader (icFeatures ctx) (inputAttrs input))

-- | An input's URL, as upstream's @Input::to_string@ names the input.
inputUrlText :: (MonadEval m) => Input -> m Text
inputUrlText input = inputStep (\ctx -> bytesToTextLossy <$> inputToUrlString ctx [] input)

-- | Upstream's line of context for what fails as an input is fetched
-- (@Input::getAccessor@ in fetchers.cc), naming it by its URL.
fetchingInput :: Text -> Text
fetchingInput shown = "while fetching the input '" <> shown <> "'"

-- | Upstream's refusal of an input that says it is final, which only its
-- internal @fetchFinalTree@ fetches (fetchTree.cc): one whose @__final@
-- is true, named by its URL.  A @__final@ that is not a Boolean is
-- refused as the input's attributes refuse one.
refuseFinalInput :: InputContext -> Input -> Checked ()
refuseFinalInput ctx input = do
  final <- maybeBoolAttr "__final" (inputAttrs input)
  when (final == Just True) $ do
    url <- inputToUrlString ctx [] input
    refuse ("input '" <> bytesToTextLossy url <> "' is not allowed to use the '__final' attribute")

-- | What nova-nix's fetch reads of a git input's attributes once the
-- fetch starts, where upstream's git scheme reads them as it fetches,
-- the revision in the hex git is handed and the declared NAR hash in
-- SRI given.
fetchGitArgs :: (MonadEval m) => Maybe Text -> Maybe Text -> Input -> m FetchGitArgs
fetchGitArgs rev narHash input = do
  url <- text =<< attr (strAttr "url")
  -- The name, which the cache is keyed by, and the NAR hash are read
  -- before the clone, where 2.36.0 reads them after it: when the clone
  -- itself would fail, a refusal of either comes here instead.
  name <- maybe (pure "source") text =<< attr (maybeStrAttr "name")
  ref <- traverse text =<< attr (maybeStrAttr "ref")
  submodules <- fromMaybe False <$> attr (maybeBoolAttr "submodules")
  shallow <- fromMaybe False <$> attr (maybeBoolAttr "shallow")
  allRefs <- fromMaybe False <$> attr (maybeBoolAttr "allRefs")
  lastModified <- fmap toInteger <$> attr (maybeIntAttr "lastModified")
  revCount <- fmap toInteger <$> attr (maybeIntAttr "revCount")
  pure
    FetchGitArgs
      { fgaUrl = url,
        fgaName = name,
        fgaRef = ref,
        fgaRev = rev,
        fgaSubmodules = submodules,
        fgaShallow = shallow,
        fgaAllRefs = allRefs,
        fgaNarHash = narHash,
        fgaLastModified = lastModified,
        fgaRevCount = revCount
      }
  where
    attr reader = inputAttr reader input
    text = decodedText "builtins.fetchGit"

-- | Fetch one revision of the input named first into the store, or its
-- work tree; returns upstream's @fetchGit@ attrset (@outPath@, @rev@,
-- @shortRev@, @revCount@, @submodules@, @lastModified@,
-- @lastModifiedDate@, @narHash@, and @dirtyRev@ and @dirtyShortRev@ for a
-- dirty work tree).  The URL's transport and @ref@ are validated before they
-- reach git ('checkGitUrl', 'checkGitRef'), and @rev@ reaches it as the
-- hex of its digest ('checkGitRev'); neither of the last two may lead
-- with @-@.  What fails as the tree is fetched does so under upstream's
-- line naming the input ('fetchingInput').  A @lastModified@ and
-- @revCount@ the input gives are handed back as 'givenFacts' says.
fetchGitRevision :: (MonadEval m) => Text -> FetchGitArgs -> m NixValue
fetchGitRevision shown args = do
  (fields, tree) <- addErrorTrace (fetchingInput shown) $
    case (,) <$> checkGitUrl (fgaUrl args) <*> traverse checkGitRef (fgaRef args) of
      Left err -> throwEvalError err
      Right (url, checkedRef) -> do
        -- Only a pinned rev is cached: a bare ref means "whatever this
        -- branch points at now", which a note taken earlier cannot
        -- answer.
        cached <- case fgaRev args of
          Nothing -> pure Nothing
          Just rev -> do
            entry <- lookupFetchCache (fetchCacheKey url (fgaName args) rev (fgaSubmodules args) (fgaShallow args))
            case entry >>= decodeFetchCache of
              Nothing -> pure Nothing
              Just fields -> do
                -- The note is only good while the tree it names is still
                -- there, and a hit has to re-record the write the fetch
                -- it stands in for would have recorded: on disk and
                -- registered are different facts, and a derivation naming
                -- an unregistered outPath fails to build.
                adopted <- adoptStorePath (fcStorePath fields)
                pure (if adopted then Just fields else Nothing)
        case cached of
          -- A pinned revision is always fetched as a commit.
          Just hit -> pure (hit, CommitTree)
          Nothing -> fetchGitUncached args {fgaUrl = url} checkedRef
  -- A declared narHash pins the tree; a mismatch is an error on the hit
  -- and fresh paths alike, never a silent recompute.  The two are
  -- compared in SRI, which spells one hash one way, and refused under no
  -- line, as @checkLocks@ in fetchers.cc at 2.36.0 refuses them: "expected"
  -- is what the fetch produced and "got" the declared pin.
  forM_ (fgaNarHash args) $ \declared ->
    let produced = "sha256-" <> fcNarHash fields
     in unless (produced == declared) $
          throwEvalError ("NAR hash mismatch in input '" <> shown <> "', expected '" <> produced <> "' but got '" <> declared <> "'")
  fetchGitResult (fgaSubmodules args) tree (givenFacts args tree fields)

-- | Where a fetch reads its tree from ('treeSource').
data TreeSource
  = -- | A commit of the repository git is handed.
    CommitSource
  | -- | The work tree of the repository on this machine at the path.
    WorkTreeSource !Text

-- | The tree a fetch reads from a repository git is handed, as upstream's
-- git scheme decides it: the work tree of one on this machine that is not
-- bare, named with neither a ref nor a revision, and a commit otherwise.
treeSource :: (MonadEval m) => FetchGitArgs -> GitRemote -> m TreeSource
treeSource args remote = case remote of
  LocalRepository path
    | isNothing (fgaRef args) && isNothing (fgaRev args) -> do
        bare <- isBareGitRepository path
        pure (if bare then CommitSource else WorkTreeSource path)
  _ -> pure CommitSource

-- | What a fetch read its tree from: a commit, or a work tree, clean or
-- dirty.
data FetchedTree = CommitTree | WorkTree !WorkTreeState

-- | Whether a work tree holds what its HEAD commit holds, as git's status
-- of it says, the files git does not track aside.
data WorkTreeState
  = CleanWorkTree
  | -- | One that does not, with the commit its HEAD names, when it names
    -- one.
    DirtyWorkTree !(Maybe Text)

-- | The facts a fetch hands back, with the @lastModified@ and @revCount@
-- the input gives in place of the commit's, as upstream's git scheme
-- takes them: a lock file states them, and they are not checked, since
-- unlike the NAR hash they pin nothing.  A work tree's @lastModified@ is
-- its own whatever is given, and so is a clean one's @revCount@ unless
-- the fetch is shallow; a shallow fetch and a dirty tree count none, so a
-- given @revCount@ stands for them.  What the fetch remembers is the
-- commit's own, so a given value never reaches another fetch.
givenFacts :: FetchGitArgs -> FetchedTree -> FetchCache -> FetchCache
givenFacts args tree fields =
  fields {fcLastModified = lastModified, fcRevCount = revCount}
  where
    lastModified = case (tree, fgaLastModified args) of
      (CommitTree, Just given) -> given
      _ -> fcLastModified fields
    revCount = case (tree, fgaRevCount args) of
      (WorkTree CleanWorkTree, _) | not (fgaShallow args) -> fcRevCount fields
      (_, Just given) -> given
      _ -> fcRevCount fields

-- | The fetch-everything refspec @allRefs@ selects, upstream's exact
-- spelling: every remote ref lands under the same local name, so a
-- pinned rev reachable from ANY ref becomes fetchable even when the
-- remote refuses a direct SHA want.
allRefsFetchSpec :: Text
allRefsFetchSpec = "refs/*:refs/*"

-- | The fetch itself, when nothing is remembered about it, with the tree
-- it read: a work tree from where it is ('fetchWorkTree'), and a commit
-- from a clone of it ('fetchGitCommit').  @checkedRef@ has already passed
-- 'checkGitRef', and the revision 'checkGitRev'.
fetchGitUncached :: (MonadEval m) => FetchGitArgs -> Maybe Text -> m (FetchCache, FetchedTree)
fetchGitUncached args checkedRef = do
  remote <- gitRemote hostPathRules (fgaUrl args)
  source <- treeSource args remote
  case source of
    CommitSource -> (,CommitTree) <$> fetchGitCommit args checkedRef remote
    WorkTreeSource path
      -- Upstream reads each submodule of a work tree from that
      -- submodule's own work tree, which nova-nix does not read, so a work
      -- tree whose submodules are asked for is read from its HEAD commit,
      -- each submodule at the commit that one records.
      | fgaSubmodules args -> (,WorkTree CleanWorkTree) <$> fetchGitCommit args checkedRef remote
      | otherwise -> fetchWorkTree args path

-- | A commit fetched into a scratch clone and copied out to the store.
-- The clone is removed once, when the fetch has succeeded, or by
-- 'onEvalError' when any step throws: a failing fetch must not leave the
-- clone behind.  A clone that cannot be removed is reported and left
-- ('discardScratchDir'), as upstream reports a temporary it cannot remove.
fetchGitCommit :: (MonadEval m) => FetchGitArgs -> Maybe Text -> GitRemote -> m FetchCache
fetchGitCommit args checkedRef remote = do
  cloneDir <- createScratchDir "nova-nix-fetchgit-"
  (fetchGitInClone args checkedRef remote cloneDir <* discardScratchDir cloneDir)
    `onEvalError` discardScratchDir cloneDir

-- | Every step of a commit's fetch that can throw, run under
-- 'fetchGitCommit'\'s scratch-dir cleanup.
fetchGitInClone :: (MonadEval m) => FetchGitArgs -> Maybe Text -> GitRemote -> Text -> m FetchCache
fetchGitInClone args checkedRef remote cloneDir = do
  clone <- checkOutCommit args checkedRef remote cloneDir
  let url = fgaUrl args
      name = fgaName args
      shallow = fgaShallow args
  rev <- gitText clone ["rev-parse", "HEAD"]
  -- Truncated history cannot answer rev-list: the count would be the
  -- fetch depth, not the revision's depth, and @revCount@ can reach a
  -- derivation's environment.  Upstream reports 0 under @shallow@ (its
  -- fetcher skips computing the attribute and eval fills the default;
  -- observed from nix-instantiate 2.33.2), so 0 is recorded here and
  -- cache hits replay it.
  revCount <-
    if shallow
      then pure 0
      else gitDecimal clone ["rev-list", "--count", "HEAD"]
  lastModified <- commitTime clone "HEAD"
  removeGitMetadata "builtins.fetchGit" cloneDir
  storePath <- copyPathToStore Fetched cloneDir name Set.empty Nothing
  narHash <- narHashOfPath cloneDir
  let fields =
        FetchCache
          { fcStorePath = storePath,
            fcRev = rev,
            fcRevCount = revCount,
            fcLastModified = lastModified,
            fcNarHash = bytesToBase64 narHash
          }
  -- Remembered only for a pinned revision; see fetchGitRevision.  @allRefs@ is
  -- deliberately not in the key: it changes only whether a fetch can
  -- succeed, never what a given revision's entry holds.
  case fgaRev args of
    Nothing -> pure ()
    Just pinned -> writeFetchCache (fetchCacheKey url name pinned (fgaSubmodules args) shallow) (encodeFetchCache fields)
  pure fields

-- | A commit fetched into an empty directory made its clone and checked out
-- there, its submodules below it where they are asked for
-- ('checkOutSubmodules'), and every file it records as executable marked
-- so.  Answers the site of the clone.
checkOutCommit :: (MonadEval m) => FetchGitArgs -> Maybe Text -> GitRemote -> Text -> m GitSite
checkOutCommit args checkedRef remote cloneDir = do
  let depthArgs = if fgaShallow args then ["--depth", "1"] else []
      -- A repository read where it is, where upstream fetches nothing: a
      -- pinned rev is itself the refspec, as upstream reads it whether or
      -- not a ref holds it, under @allRefs@ too: a depth-1 fetch of a
      -- branch tip cannot contain any other revision, so asking for the
      -- SHA is what lets @shallow@ and @rev@ compose.  @allRefs@ with no
      -- rev fetches everything.
      fetchTarget
        | Just pinned <- fgaRev args = pinned
        | fgaAllRefs args = allRefsFetchSpec
        | otherwise = fromMaybe defaultFetchRef checkedRef
      -- The pinned rev when there is one; under an allRefs fetch with
      -- only a ref, that ref (FETCH_HEAD after a refs/* fetch is
      -- whichever ref arrived last, not the named one); otherwise
      -- whatever the fetch brought down.
      fetchedTarget = case (fgaRev args, fgaAllRefs args, checkedRef) of
        (Just pinned, _, _) -> pinned
        (Nothing, True, Just ref) -> ref
        _ -> fetchHeadRef
  -- The commit reaches the clone as upstream's fetch reaches it
  -- ('commitReach'); every other step runs in the clone as upstream's git
  -- library reads a commit, under none of the variables that would point
  -- git at another repository and none of the user's configuration
  -- ('CommitEnvironment').
  reach <- commitReach remote
  -- The template, and the empty file git reads as the global
  -- configuration, are written before the repository is made.
  writeScratchFile cloneDir (map TE.encodeUtf8 (cloneTemplate ++ ["info", "attributes"])) committedAttributes
  writeScratchFile cloneDir (map TE.encodeUtf8 cloneConfiguration) ""
  let clone = GitSite cloneDir commitConfig (CommitEnvironment (T.intercalate "/" (cloneDir : cloneConfiguration)))
      git subcommand = void (gitOutput clone subcommand "")
  -- The clone's repository is bare while the commit is fetched into it,
  -- as upstream's cache is, so a fetch may write any branch, the one its
  -- HEAD names among them, which git refuses to move under a work tree;
  -- it takes its work tree once the commit is there.
  git ["init", "--quiet", "--bare", "--template=" <> templateDirectory cloneDir, ".git"]
  git ["remote", "add", "origin", "--", gitRemoteText remote]
  checkoutTarget <- case reach of
    ReadInPlace -> do
      -- @--@ before the remote: git keeps parsing options after it, so
      -- without a separator a refspec is indistinguishable from a flag.
      git (["fetch", "--quiet"] ++ depthArgs ++ ["--", "origin", fetchTarget])
      pure fetchedTarget
    FetchedByGit -> fetchAsUpstream args checkedRef remote (GitSite cloneDir gitTransportConfig InheritedEnvironment)
  git ["config", "core.bare", "false"]
  -- Forced, as a fetch may have given HEAD the commit the work tree,
  -- empty, is then taken to have deleted.  Trailing @--@, not leading:
  -- @git checkout -- X@ reads X as a pathspec, the opposite of what a
  -- leading separator means elsewhere.
  -- A pinned revision is checked out as the commit it names: by its digest
  -- alone, git would check out a branch of that name first, and under
  -- @allRefs@ the repository it is fetched from can have one, at any commit.
  git ["checkout", "--quiet", "--force", maybe checkoutTarget (<> "^{commit}") (fgaRev args), "--"]
  markExecutablesFromIndex clone
  when (fgaSubmodules args) (checkOutSubmodules args remote clone)
  pure clone

-- | The submodules of the commit checked out at a site, each fetched and
-- checked out at its path there ('checkOutCommit'), and its own below it,
-- as upstream's git scheme fetches each as an input of its own: the
-- commit the tree records, from the URL @.gitmodules@ gives
-- ('submoduleUrl'), with every ref the repository there has.  So no
-- setting of @.gitmodules@ but its path, its URL and its branch counts,
-- and git runs no more of what the user's configuration names than it
-- does for any commit.  A @.gitmodules@ git cannot parse is refused, and one
-- that includes another file has that left unread.
checkOutSubmodules :: (MonadEval m) => FetchGitArgs -> GitRemote -> GitSite -> m ()
checkOutSubmodules args remote clone = do
  entries <- treeEntries <$> gitOutput clone ["ls-tree", "-r", "-z", "--full-tree", "HEAD"] ""
  forM_ [teObject entry | entry <- entries, tePath entry == [".gitmodules"], isRegularFile (teMode entry)] $ \modules -> do
    -- Listed whole, since git gives a search that matches nothing and a file
    -- it cannot parse one exit code, and from standard input, since git does
    -- not know a byte order mark in what it reads as a blob.
    contents <- gitOutput clone ["cat-file", "blob", bytesToTextLossy modules] ""
    listed <- gitOutput clone ["config", "-z", "--no-includes", "--file", "-", "--list"] contents
    let submodules = commitSubmodules listed entries
    base <-
      if any (isRelativeUrl . smUrl) submodules
        then Just . TE.encodeUtf8 <$> submoduleUrlBase remote clone
        else pure Nothing
    traverse_ (checkOutSubmodule args base clone) submodules

-- | One submodule of the commit checked out at a site
-- ('checkOutSubmodules'), given what its repository's relative URLs start
-- from, where one of them is relative.  Its ref is held to what the input's
-- own reading holds it to and no more, as its commit is fetched whatever ref
-- it is on, and git is handed none.
checkOutSubmodule :: (MonadEval m) => FetchGitArgs -> Maybe BS.ByteString -> GitSite -> Submodule -> m ()
checkOutSubmodule args base clone submodule = do
  url <- case submoduleUrl base (smUrl submodule) of
    Just resolved -> gitUrlAttribute hostPathRules resolved
    Nothing -> throwEvalError ("resolving Git submodule URL '" <> bytesToTextLossy (smUrl submodule) <> "'")
  input <- inputStep (`inputFromAttrs` submoduleAttrs url (maybe "HEAD" TE.encodeUtf8 (fgaRef args)) submodule)
  shown <- inputUrlText input
  addErrorTrace (fetchingInput shown) $ do
    rev <- inputFeatureAttr inputRev input >>= traverse (either throwEvalError pure . checkGitRev)
    submoduleArgs <- fetchGitArgs rev Nothing input
    checkedUrl <- either throwEvalError pure (checkGitUrl (fgaUrl submoduleArgs))
    submoduleRemote <- gitRemote hostPathRules checkedUrl
    place <- submodulePlace clone (smPath submodule)
    void (checkOutCommit submoduleArgs {fgaUrl = checkedUrl} (Just defaultFetchRef) submoduleRemote place)

-- | What a relative URL in the @.gitmodules@ of a commit starts from, given
-- the repository it is of and the site it is checked out at, as upstream's
-- git library has it, under the user's configuration, which may put
-- another URL for one (@url.BASE.insteadOf@).  For a repository that is
-- fetched it is the URL it is fetched from; for one read where it is, the
-- URL of its default remote, the one the branch its HEAD names tracks or
-- else @origin@, or with neither, its own path ('repositoryPath').  A
-- remote the configuration gives settings but no URL is none.
submoduleUrlBase :: (MonadEval m) => GitRemote -> GitSite -> m Text
submoduleUrlBase remote clone =
  commitReach remote >>= \case
    FetchedByGit -> gitFetchUrl hostPathRules remote >>= asConfigured (workTreeSite (gsRepository clone))
    ReadInPlace -> do
      -- git answers 1 for a HEAD that names a commit and no branch.
      branch <- gitLineUnless [1] site ["symbolic-ref", "--quiet", "HEAD"]
      tracked <- if T.null branch then pure "" else gitLine site ["for-each-ref", "--format=%(upstream:remotename)", branch]
      -- git answers 1 for a key that is not set.
      urls <- traverse (\name -> gitLineUnless [1] site ["config", "--get", "remote." <> name <> ".url"]) (filter (`notElem` ["", "."]) [tracked, "origin"])
      maybe (repositoryPath site) (asConfigured site) (find (not . T.null) urls)
  where
    site = workTreeSite (gitRemoteText remote)
    -- The URL the configuration puts for one, with nothing contacted.
    asConfigured at url = gitLine at ["ls-remote", "--get-url", "--", url]

-- | The path of the repository at a site that is not bare: its work tree,
-- or for a linked one, whose git directory is not the one it shares, the
-- directory that one is in.
repositoryPath :: (MonadEval m) => GitSite -> m Text
repositoryPath site = do
  own <- gitLine site ["rev-parse", "--git-dir"]
  shared <- gitLine site ["rev-parse", "--git-common-dir"]
  if own == shared
    then gitLine site ["rev-parse", "--show-toplevel"]
    else pure (T.dropWhileEnd (/= '/') shared)

-- | The directory a checkout made at a submodule's path, empty and reached
-- through directories alone.  Anything else there is refused: on a disk
-- that takes two spellings for one name, a link the commit holds may stand
-- for a directory on the way, and what is written through it would land
-- where it leads.
submodulePlace :: (MonadEval m) => GitSite -> [BS.ByteString] -> m Text
submodulePlace clone path = do
  place <- foldM below (gsRepository clone) path
  held <- listDirectory place
  if null held then pure place else refused
  where
    below dir component = do
      listed <- listDirectory dir
      case find ((== component) . TE.encodeUtf8 . fst) listed of
        Nothing -> refused
        Just (name, listedType) -> do
          let entry = dir <> "/" <> name
          kind <- entryFileType entry listedType
          if kind == "directory" then pure entry else refused
    refused = throwEvalError ("builtins.fetchGit: the checkout holds no empty directory at the path of the submodule '" <> bytesToTextLossy (pathBytes path) <> "'")

-- | A work tree fetched as upstream's git scheme fetches one, from where
-- it is: the files git tracks there as they are on disk, whatever its
-- HEAD commit holds ('copyWorkTreeToStore').  A tree whose index differs
-- from that commit's tree, or whose files differ from the index, is
-- dirty, as upstream's git library decides it for a status
-- ('workTreeStatus'), and warned of: it has no revision, and names the
-- commit, when there is one, only as it is dirty ('dirtyRevisions').  Its
-- @lastModified@ is the commit's, or 0 while HEAD names none, and so is a
-- clean one's @revCount@ unless the fetch is shallow; a dirty one counts
-- none.  Nothing is remembered of it, since what it holds is no
-- commit's.
fetchWorkTree :: (MonadEval m) => FetchGitArgs -> Text -> m (FetchCache, FetchedTree)
fetchWorkTree args path = do
  headRev <- workTreeHead path
  (dirty, files) <- workTreeStatus path headRev
  let state = if dirty then DirtyWorkTree headRev else CleanWorkTree
  case state of
    DirtyWorkTree _ -> warnMessage ("Git tree '" <> path <> "' is dirty")
    CleanWorkTree -> pure ()
  lastModified <- maybe (pure 0) (commitTime (workTreeSite path)) headRev
  revCount <- case (state, headRev) of
    (CleanWorkTree, Just commit) | not (fgaShallow args) -> gitDecimal (workTreeSite path) ["rev-list", "--count", commit]
    _ -> pure 0
  (storePath, narHash) <- copyWorkTreeToStore path files (fgaName args)
  let fields =
        FetchCache
          { fcStorePath = storePath,
            fcRev = case (state, headRev) of
              (CleanWorkTree, Just commit) -> commit
              _ -> nullRevision,
            fcRevCount = revCount,
            fcLastModified = lastModified,
            fcNarHash = bytesToBase64 narHash
          }
  pure (fields, WorkTree state)

-- | Whether a work tree is dirty, and what of it a fetch reads, as
-- upstream's git library decides both for a status: the index held
-- against the HEAD commit's tree, given the commit, and each entry of the
-- index that is no submodule held against what the work tree holds at
-- its path ('compareIndexEntry').  git lists the index, the tree, the
-- settings and the attributes; it runs over none of the work tree's
-- files, so no filter program the configuration names runs.
workTreeStatus :: (MonadEval m) => Text -> Maybe Text -> m (Bool, WorkTreeFiles)
workTreeStatus path headRev = do
  -- git answers 1 where no key matches, and the defaults stand.
  listedSettings <- gitOutputUnless [1] site ["config", "-z", "--get-regexp", "^core\\.(autocrlf|filemode|symlinks|eol|safecrlf)$"] ""
  settings <- either (throwEvalError . ("builtins.fetchGit: " <>)) pure (workTreeSettings listedSettings)
  entries <- indexEntries <$> gitOutput site ("ls-files" : indexListingOptions) ""
  headTree <- traverse (\commit -> treeEntries <$> gitOutput site ["ls-tree", "-r", "-z", "--full-tree", commit] "") headRev
  let files = [entry | entry <- entries, isRegularFile (ieMode entry), ieStage entry == 0]
  attributes <-
    if null files
      then pure Map.empty
      else pathAttributes <$> gitOutput site ["check-attr", "-z", "--stdin", "text", "crlf", "eol", "ident"] (BS.concat [pathBytes (iePath entry) <> "\0" | entry <- files])
  compared <- traverse (\entry -> (,) entry <$> compareIndexEntry path settings attributes entry) entries
  carriageReturns <- indexBlobsHoldingCr path (Set.toList (Set.fromList [object | (_, HangsOnIndexCr object _ _) <- compared]))
  let states = [(entry, settledState carriageReturns outcome) | (entry, outcome) <- compared]
      changed = any ((/= Unchanged) . snd) states
  pure (indexDiffersFromHead headTree entries || changed, workTreeListing entries states)
  where
    site = workTreeSite path

-- | How an index entry stands against what the work tree holds at its
-- path ('entryComparison'), or, where an automatic end-of-line conversion
-- asks whether the index's blob holds a carriage return, the blob and how
-- the entry stands either way.  Where the content decides, the file is
-- read and the blob it would be stored as named and held to the index's,
-- the conversions its attributes name applied first; a conversion that
-- refuses the content fails with the refusal upstream's status reports
-- for a file it hashes, which is only one whose stat upstream's git
-- library cannot trust, where every file whose content decides is read
-- here.  The outcome is forced before it is given, so no file's content
-- outlives its comparison.
compareIndexEntry :: (MonadEval m) => Text -> WorkTreeSettings -> Map [BS.ByteString] PathAttributes -> IndexEntry -> m EntryOutcome
compareIndexEntry path settings attributes entry = do
  node <- workTreeNode path (iePath entry)
  outcome <- case entryComparison settings entry node of
    Decided state -> pure (Settled state)
    StoredTarget target -> pure (Settled (storedAs target))
    StoredFile -> Settled . storedAs <$> workTreeFile path (iePath entry)
    StoredCleaned -> do
      let rules = cleaning (wsLines settings) (Map.findWithDefault unspecifiedAttributes (iePath entry) attributes)
      identless <- withoutIdent rules <$> workTreeFile path (iePath entry)
      when (refusesContent rules identless) $
        throwEvalError ("getting working directory status: LF would be replaced by CRLF in '" <> bytesToTextLossy (pathBytes (iePath entry)) <> "' (libgit2 error code = 24)")
      pure $
        if asksIndexCarriageReturn rules identless
          then HangsOnIndexCr (ieObject entry) (storedAs (convertLineEndings rules True identless)) (storedAs (convertLineEndings rules False identless))
          else Settled (storedAs (convertLineEndings rules False identless))
  pure $! outcome
  where
    storedAs content = if blobObjectId (objectFormat (ieObject entry)) content == ieObject entry then Unchanged else Changed

-- | Of the index's blobs named, those that hold a carriage return, read
-- by one @git cat-file --batch@ for all of them, each answer taken in as
-- it comes, so no blob's content is held.  A blob the repository does
-- not hold holds none, as upstream's git library answers when it cannot
-- look one up.
indexBlobsHoldingCr :: (MonadEval m) => Text -> [BS.ByteString] -> m (Set.Set BS.ByteString)
indexBlobsHoldingCr _ [] = pure Set.empty
indexBlobsHoldingCr path objects = do
  result <- foldProgramOutput (gitProgram (workTreeSite path) args (BS.concat [object <> "\n" | object <- objects])) (blobAnswers objects) readBlobAnswers
  case (resultStatus result, blobsHoldingCr (resultOutput result)) of
    (0, Right holding) -> pure holding
    (0, Left unread) -> throwEvalError ("builtins.fetchGit: git " <> T.unwords args <> " gave " <> unread)
    _ -> throwEvalError (gitFailure args result)
  where
    args = ["cat-file", "--batch"]

-- | The revision of no commit, which upstream gives a work tree that has
-- none of its own: forty zeros.
nullRevision :: Text
nullRevision = T.replicate 40 "0"

-- | The commit a work tree's HEAD names, or 'Nothing' while it names none
-- in a repository with no commit yet, which git's @rev-parse@ answers
-- with the status it gives a name that names nothing.
workTreeHead :: (MonadEval m) => Text -> m (Maybe Text)
workTreeHead path = do
  result <- runGit (workTreeSite path) args ""
  case resultStatus result of
    0 -> pure (Just (T.strip (TE.decodeUtf8Lenient (resultOutput result))))
    1 -> pure Nothing
    _ -> throwEvalError (gitFailure args result)
  where
    args = ["rev-parse", "--verify", "--quiet", "HEAD"]

-- | Where a fetch runs git: in the repository at a path, with the
-- settings given ahead of each subcommand, under an environment.
data GitSite = GitSite
  { gsRepository :: !Text,
    gsSettings :: ![Text],
    gsEnvironment :: !GitEnvironment
  }

-- | How git runs at a site, as what upstream reads there with.
data GitEnvironment
  = -- | As upstream's git library reads a repository: under this process's
    -- environment without the variables that would point git at another
    -- repository than the one at the site ('repositoryVariables') and the
    -- configuration it gives ('configurationVariables'), which the library
    -- reads none of, and as 'gitProgram' says.
    RepositoryEnvironment
  | -- | As upstream's git library reads a commit it fetched, whose files
    -- no configuration changes: as 'RepositoryEnvironment', and under none
    -- of the user's configuration files, the system's
    -- (@GIT_CONFIG_NOSYSTEM@) nor the global one, for which git reads the
    -- file named here, an empty one (@GIT_CONFIG_GLOBAL@, under which git
    -- reads no XDG one either).  So no hook, filter, template or other
    -- program the user's configuration names, by a conditional include
    -- or not, reaches git there.
    CommitEnvironment !Text
  | -- | As upstream runs git itself to fetch a commit: under this process's
    -- whole environment, with the git directory of the repository at the
    -- site named on the command line, which no variable overrides, as
    -- upstream names its own, and with its standard input and error this
    -- process's, as upstream leaves a program it runs.  Of the settings
    -- the site gives ('gitTransportConfig'), those that hold git to the
    -- transports a fetch may use are ones upstream does not pass; the
    -- rest are of a checkout, which a fetch does not read.
    InheritedEnvironment

-- | A work tree's repository, under the repository's own configuration,
-- as upstream's git library reads one: none of the settings a clone is
-- made under ('gitTransportConfig'), which would change what git sees
-- there.
workTreeSite :: Text -> GitSite
workTreeSite path = GitSite path [] RepositoryEnvironment

-- | The settings of each step of a commit's fetch that runs as upstream's
-- git library reads a commit ('CommitEnvironment'): those that hold git
-- to the transports a fetch allows ('gitTransportConfig'), and long
-- paths, which Git for Windows writes past the limit Windows sets only
-- where @core.longpaths@ says so, a setting the user's configuration,
-- which git does not read there, would otherwise give.
commitConfig :: [Text]
commitConfig = gitTransportConfig ++ ["-c", "core.longpaths=true"]

-- | The clone's template, as git is handed it.
templateDirectory :: Text -> Text
templateDirectory cloneDir = T.intercalate "/" (cloneDir : cloneTemplate)

-- | Where the clone's template is below the clone, as the components that
-- name it: in its git directory, which no checkout writes into and the
-- copy to the store leaves out.
cloneTemplate :: [Text]
cloneTemplate = [".git", "nova-nix-template"]

-- | Where the empty file git reads as the global configuration at the
-- clone is below the clone ('CommitEnvironment'), in its git directory
-- too.
cloneConfiguration :: [Text]
cloneConfiguration = [".git", "nova-nix-configuration"]

-- | The attributes of the clone's template, which git reads from each
-- repository's @info/attributes@ ahead of every other: none of those
-- that convert a file as a checkout writes it holds, whatever a
-- @.gitattributes@ or the configuration says.
committedAttributes :: BS.ByteString
committedAttributes = "* -text -eol -crlf -ident -filter -working-tree-encoding\n"

-- | Run git at a site with the arguments and the input given, its
-- streams as bytes, which no locale decodes ('runProgram').
runGit :: (MonadEval m) => GitSite -> [Text] -> BS.ByteString -> m (ProgramResult BS.ByteString)
runGit site args input = runProgram (gitProgram site args input)

-- | How git runs at a site with the arguments and the input given
-- ('runGit').  Where upstream reads the repository with its git library,
-- git reads it as that library does: with no file system monitor, a
-- program the configuration may name that git starts as it reads the
-- index, which an empty @core.fsmonitor@ turns off in every release of
-- git, where an older one takes @false@ for a program to run; with the
-- replacements @refs\/replace@ names ignored; with attributes read from
-- the work tree whatever @attr.tree@ names; with no object a partial
-- clone lacks fetched from its remote, where git is new enough to read
-- the variable that says so; and under none of the variables that point
-- git at another repository ('GitEnvironment' says which), reading the
-- input given.  Where upstream runs git itself to fetch a commit, git
-- runs as upstream runs it, with none of these and its standard input
-- this process's, so no input is given.
gitProgram :: GitSite -> [Text] -> BS.ByteString -> ProgramRun
gitProgram site args input = case gsEnvironment site of
  RepositoryEnvironment -> asLibraryReads (repositoryVariables ++ configurationVariables) []
  CommitEnvironment global -> asLibraryReads (repositoryVariables ++ configurationVariables) [("GIT_CONFIG_NOSYSTEM", "1"), ("GIT_CONFIG_GLOBAL", global)]
  InheritedEnvironment ->
    ProgramRun
      { runName = "git",
        runArguments = gsSettings site ++ ["-C", gsRepository site, "--git-dir", ".git"] ++ args,
        runWithout = [],
        runWith = [],
        runInput = InheritedInput,
        runErrors = InheritedErrors
      }
  where
    asLibraryReads without with =
      ProgramRun
        { runName = "git",
          runArguments = gsSettings site ++ ["-c", "core.fsmonitor=", "-c", "attr.tree=", "--no-replace-objects", "-C", gsRepository site] ++ args,
          runWithout = without,
          runWith = ("GIT_NO_LAZY_FETCH", "1") : with,
          runInput = WrittenInput input,
          runErrors = CapturedErrors
        }

-- | What git writes at a site with the input given; a nonzero exit
-- throws with git's stderr.
gitOutput :: (MonadEval m) => GitSite -> [Text] -> BS.ByteString -> m BS.ByteString
gitOutput = gitOutputUnless []

-- | 'gitOutput' where git's exit with one of the statuses given writes
-- nothing that counts.
gitOutputUnless :: (MonadEval m) => [Int] -> GitSite -> [Text] -> BS.ByteString -> m BS.ByteString
gitOutputUnless silent site args input = do
  result <- runGit site args input
  case resultStatus result of
    0 -> pure (resultOutput result)
    status | status `elem` silent -> pure BS.empty
    _ -> throwEvalError (gitFailure args result)

-- | The text git writes at a site, a revision or a decimal, without the
-- space around it.
gitText :: (MonadEval m) => GitSite -> [Text] -> m Text
gitText site args = T.strip . TE.decodeUtf8Lenient <$> gitOutput site args ""

-- | The line git writes at a site, a path or a URL, as it is but for the
-- newline that ends it.
gitLine :: (MonadEval m) => GitSite -> [Text] -> m Text
gitLine = gitLineUnless []

-- | 'gitLine' where git's exit with one of the statuses given writes
-- nothing that counts.
gitLineUnless :: (MonadEval m) => [Int] -> GitSite -> [Text] -> m Text
gitLineUnless silent site args = do
  written <- gitOutputUnless silent site args ""
  decodedText "builtins.fetchGit" (fromMaybe written (BS.stripSuffix "\n" written))

-- | A decimal git writes at a site.
gitDecimal :: (MonadEval m) => GitSite -> [Text] -> m Integer
gitDecimal site args = decodeDecimal "builtins.fetchGit" =<< gitText site args

-- | The time of a commit, as git shows it of the repository at a site.  A
-- signature git would check, and report before the time where
-- @log.showSignature@ is set, is no part of it.
commitTime :: (MonadEval m) => GitSite -> Text -> m Integer
commitTime site commit = gitDecimal site ["show", "-s", "--no-show-signature", "--format=%ct", commit]

-- | The variables of this process's environment git runs without where
-- it reads a repository as upstream's git library does, which reads none
-- of them: an index file, an object directory or a git directory one
-- names, as git names them to a hook it runs, would be read and written
-- in place of the repository's.  They are those git itself drops to
-- reach another repository than the one its environment names (@git
-- rev-parse --local-env-vars@) but the configuration it gives
-- ('configurationVariables'), which git keeps there; the namespace its
-- refs are read under; the tree it would read attributes from in place
-- of the work tree; the quarantine git gives a hook that receives a
-- push, under which git refuses to write any ref; and the template a
-- repository git makes is made from, which outranks the one a command
-- line names in its configuration.
repositoryVariables :: [Text]
repositoryVariables =
  [ "GIT_ALTERNATE_OBJECT_DIRECTORIES",
    "GIT_CONFIG",
    "GIT_OBJECT_DIRECTORY",
    "GIT_DIR",
    "GIT_WORK_TREE",
    "GIT_IMPLICIT_WORK_TREE",
    "GIT_GRAFT_FILE",
    "GIT_INDEX_FILE",
    "GIT_NO_REPLACE_OBJECTS",
    "GIT_REPLACE_REF_BASE",
    "GIT_PREFIX",
    "GIT_SHALLOW_FILE",
    "GIT_COMMON_DIR",
    "GIT_NAMESPACE",
    "GIT_ATTR_SOURCE",
    "GIT_QUARANTINE_PATH",
    "GIT_TEMPLATE_DIR"
  ]

-- | The variables of this process's environment that give git
-- configuration, each key and value of @GIT_CONFIG_COUNT@'s numbered
-- among it, which upstream's git library reads none of and git keeps
-- where it runs in another repository than the one its environment
-- names.
configurationVariables :: [Text]
configurationVariables = ["GIT_CONFIG_PARAMETERS", "GIT_CONFIG_COUNT"]

-- | The refusal of a git subcommand that failed.
gitFailure :: [Text] -> ProgramResult output -> Text
gitFailure args result = "builtins.fetchGit: git " <> T.unwords args <> " failed: " <> bytesToTextLossy (resultErrors result)

-- | The options @git ls-files@ lists the index under as 'indexEntries'
-- reads it.
indexListingOptions :: [Text]
indexListingOptions = ["-z", "-v", "--stage"]

-- | Mark every file git records as executable in the work tree of the
-- repository at a site, each by the bytes git lists its path with, which
-- no locale decodes.  On POSIX git's checkout has set the bit; on
-- Windows the mode has nowhere to live on disk, so it is read back from
-- the index before @.git@ is stripped.
markExecutablesFromIndex :: (MonadEval m) => GitSite -> m ()
markExecutablesFromIndex site = do
  listing <- gitOutput site ("ls-files" : indexListingOptions) ""
  traverse_ (setExecutableFile (gsRepository site)) (executablePaths (indexEntries listing))

-- | What @builtins.fetchGit@ hands back, from the few facts about a fetch
-- that are worth keeping.  Shared by the fetch and by the cache, so the two
-- cannot describe the same tree differently.
data FetchCache = FetchCache
  { fcStorePath :: !Text,
    fcRev :: !Text,
    fcRevCount :: !Integer,
    fcLastModified :: !Integer,
    fcNarHash :: !Text
  }
  deriving (Eq, Show)

-- | What @builtins.fetchGit@ gives for a tree fetched, from the facts
-- about it, with the attributes that name a dirty work tree's commit.
fetchGitResult :: (MonadCData m) => Bool -> FetchedTree -> FetchCache -> m NixValue
fetchGitResult submodules tree fields =
  let lastModifiedDate =
        T.pack
          ( formatTime
              defaultTimeLocale
              "%Y%m%d%H%M%S"
              (posixSecondsToUTCTime (fromIntegral (fcLastModified fields)))
          )
   in valuesSet SetFetchGit $
        Map.fromList
          ( [ ("outPath", storePathString (canonPathValue (fcStorePath fields))),
              ("rev", mkStr (fcRev fields)),
              ("shortRev", mkStr (shortRevision (fcRev fields))),
              ("revCount", VInt (fromIntegral (fcRevCount fields))),
              ("submodules", VBool submodules),
              ("lastModified", VInt (fromIntegral (fcLastModified fields))),
              ("lastModifiedDate", mkStr lastModifiedDate),
              ("narHash", mkStr ("sha256-" <> fcNarHash fields))
            ]
              ++ dirtyRevisions tree
          )

-- | The attributes that name the commit a dirty work tree's HEAD names,
-- as upstream adds them: the revision and its short form, each marked
-- dirty.  A clean tree has none, and nor does a dirty one whose HEAD
-- names no commit yet.
dirtyRevisions :: FetchedTree -> [(Text, NixValue)]
dirtyRevisions tree = case tree of
  WorkTree (DirtyWorkTree (Just commit)) ->
    [ ("dirtyRev", mkStr (commit <> dirtySuffix)),
      ("dirtyShortRev", mkStr (shortRevision commit <> dirtySuffix))
    ]
  _ -> []
  where
    dirtySuffix = "-dirty"

-- | A revision's short form, its first seven hex digits.
shortRevision :: Text -> Text
shortRevision = T.take 7

-- | What a remembered fetch is filed under.  Everything that decides what
-- comes back is in the key, so a hit cannot describe a different fetch: the
-- URL, as @fixGitURL@ makes it, so every spelling of one repository shares
-- its entries, as upstream's Git cache is keyed by the location derived
-- from that URL (git.cc); the store name; the revision; whether submodules
-- were taken; and whether the clone was shallow.
--
-- @shallow@ is in the key even though it cannot change the tree, because it
-- decides @revCount@: a shallow fetch reports 0 where a full clone of the
-- same rev counts the real depth.  Sharing an entry between the two would
-- let whichever ran first decide what the other sees, and @revCount@ can
-- reach a derivation's environment, so that is a reproducibility problem
-- rather than a stale-data one.
--
-- The leading version tag invalidates every entry written before a change
-- in what the fields mean, and the one that says submodules were taken
-- those written before a change in which are.
fetchCacheKey :: Text -> Text -> Text -> Bool -> Bool -> Text
fetchCacheKey url name rev submodules shallow =
  T.intercalate
    "\n"
    [ "fetchGit-2",
      url,
      name,
      rev,
      if submodules then "submodules-2" else "no-submodules",
      if shallow then "shallow" else "full"
    ]

-- | One field per line, in a fixed order.  Anything that does not read back
-- as exactly five lines is treated as no entry at all.
encodeFetchCache :: FetchCache -> Text
encodeFetchCache fields =
  T.intercalate
    "\n"
    [ fcStorePath fields,
      fcRev fields,
      T.pack (show (fcRevCount fields)),
      T.pack (show (fcLastModified fields)),
      fcNarHash fields
    ]

-- | Read back what 'encodeFetchCache' wrote: 'Nothing' unless there are
-- exactly five lines, both counts are decimal and the NAR hash is a whole
-- base64 SHA-256.
decodeFetchCache :: Text -> Maybe FetchCache
decodeFetchCache raw = case T.splitOn "\n" raw of
  [storePath, rev, revCount, lastModified, narHash] -> do
    count <- readDecimalMaybe revCount
    modified <- readDecimalMaybe lastModified
    -- Every field is checked, the last one included.  Truncation before
    -- the last field yields fewer than five and is rejected above, but a
    -- write cut inside narHash still yields five and would otherwise
    -- decode as valid with a short hash - and an entry is trusted for as
    -- long as its store path survives.
    validBase64Sha256 narHash
    pure
      FetchCache
        { fcStorePath = storePath,
          fcRev = rev,
          fcRevCount = count,
          fcLastModified = modified,
          fcNarHash = narHash
        }
  _ -> Nothing
  where
    readDecimalMaybe t = case TR.decimal t of
      Right (value, rest) | T.null rest -> Just value
      _ -> Nothing
    -- Base64 of 32 bytes: 44 characters, the last one the single pad.
    validBase64Sha256 t =
      if T.length t == 44 && T.all isBase64Char (T.init t) && T.last t == '='
        then Just ()
        else Nothing
    isBase64Char c = isAsciiUpper c || isAsciiLower c || isDigit c || c == '+' || c == '/'

-- | The remote git is handed for a git input's URL under the path rules
-- given, as upstream's git scheme hands git one (@getRepoInfo@ in
-- git.cc): for a @file@ URL, a 'LocalRepository' at the URL's path
-- ('Url.gitUrlPath'), made absolute against the current directory with
-- upstream's warning when it is relative, and named on the drive the
-- evaluator reads it on ('qualifyPath'), where git, run in the scratch
-- clone, would read it on that directory's drive; for any other URL, a
-- 'RemoteRepository' at the URL as it is.
gitRemote :: (MonadEval m) => PathRules -> Text -> m GitRemote
gitRemote rules url = do
  parsed <- inputStep (const (Url.parseUrl Url.Strict (TE.encodeUtf8 url)))
  if Url.urlScheme parsed /= "file"
    then pure (RemoteRepository url)
    else do
      path <- decodedText "builtins.fetchGit" =<< inputStep (const (Url.gitUrlPath rules (Url.urlPath parsed)))
      absolute <-
        if "/" `T.isPrefixOf` path || Url.isAbsoluteHostPath rules (TE.encodeUtf8 path)
          then pure path
          else do
            warnMessage ("Fetching Git repository '" <> url <> "', which uses a path relative to the current directory. This is not supported and will stop working in a future release. See https://github.com/NixOS/nix/issues/12281 for details.")
            (<> ("/" <> path)) <$> currentDirectory
      LocalRepository <$> qualifyPath absolute

-- | The repository git is handed for a git input ('gitRemote').
data GitRemote
  = -- | A repository on this machine, by its absolute path.
    LocalRepository !Text
  | -- | A repository git reaches by its URL.
    RemoteRepository !Text
  deriving (Eq, Show)

-- | What git is handed for a repository: its path or its URL.
gitRemoteText :: GitRemote -> Text
gitRemoteText remote = case remote of
  LocalRepository path -> path
  RemoteRepository url -> url

-- | How upstream's git scheme reaches a commit of the repository it is
-- handed ('commitReach').
data CommitReach
  = -- | It reads the repository where it is with its git library.
    ReadInPlace
  | -- | It fetches the commit with git, under the environment it
    -- inherits.
    FetchedByGit

-- | How upstream's git scheme reaches a commit of the repository git is
-- handed: one of a repository on this machine that is not bare it reads
-- where it is, and one of a bare repository, as of a remote, it fetches.
commitReach :: (MonadEval m) => GitRemote -> m CommitReach
commitReach remote = case remote of
  LocalRepository path -> do
    bare <- isBareGitRepository path
    pure (if bare then FetchedByGit else ReadInPlace)
  RemoteRepository _ -> pure FetchedByGit

-- | A commit of a remote or a bare repository fetched into the clone at
-- the site as upstream's git scheme fetches one into the bare cache it
-- keeps: git run as upstream runs it ('InheritedEnvironment'), its
-- progress on this process's standard error, from the URL upstream hands
-- it ('gitFetchUrl'), for the refspec upstream asks for: every ref under
-- @allRefs@, a pinned revision into a ref of upstream's own, and
-- otherwise the ref the call names, or the one the remote's HEAD names
-- where it names none ('remoteHeadRef').  A fetch git fails is refused
-- with upstream's words.  Answers what the clone then checks out: the
-- revision, or the ref the fetch wrote.
fetchAsUpstream :: (MonadEval m) => FetchGitArgs -> Maybe Text -> GitRemote -> GitSite -> m Text
fetchAsUpstream args checkedRef remote site = do
  url <- gitFetchUrl hostPathRules remote
  ref <- case checkedRef of
    Just given -> pure given
    Nothing
      | isNothing (fgaRev args) || fgaAllRefs args -> remoteHeadRef url
      | otherwise -> pure "HEAD"
  let fetchRef
        | fgaAllRefs args = allRefsFetchSpec
        | Just pinned <- fgaRev args = pinned <> ":refs/" <> upstreamRefNamespace <> "/tip-" <> T.take 2 pinned
        | "refs/" `T.isPrefixOf` ref = ref <> ":" <> ref
        | ref == "HEAD" = "HEAD:HEAD"
        | otherwise = "refs/heads/" <> ref <> ":refs/heads/" <> ref
      depthArgs = if fgaShallow args then ["--depth", "1"] else []
  result <- runGit site (["fetch", "--progress", "--force"] ++ depthArgs ++ ["--", url, fetchRef]) ""
  when (resultStatus result /= 0) $
    throwEvalError ("Failed to fetch git repository '" <> url <> "'")
  pure $ case fgaRev args of
    Just pinned -> pinned
    Nothing
      | fgaAllRefs args || "refs/" `T.isPrefixOf` ref || ref == "HEAD" -> ref
      | otherwise -> "refs/heads/" <> ref

-- | The namespace upstream's git scheme fetches a pinned revision into, a
-- ref of its own, so that a later fetch of a revision near it has
-- something to negotiate against.
upstreamRefNamespace :: Text
upstreamRefNamespace = "__nix_internal_fetchers_48ae34d6b380c5ec__"

-- | The URL git is handed to fetch a repository from where it fetches as
-- upstream does, under the path rules given: a remote's URL without the
-- @dir@ its query may name, a directory of a flake that is no part of the
-- repository's address, and a repository on this machine by the path
-- 'gitRemote' qualifies, so that git, which runs in a scratch directory,
-- reaches the drive or the share the path is on, as the file URL
-- 'gitUrlAttribute' makes of a path, with no query, which git would take
-- for part of the file's name.
gitFetchUrl :: (MonadEval m) => PathRules -> GitRemote -> m Text
gitFetchUrl rules remote = case remote of
  LocalRepository path -> do
    parsed <- inputStep (const (Url.fetchGitUrl rules (TE.encodeUtf8 path)))
    decodedText "builtins.fetchGit" (Url.renderUrl parsed {Url.urlQuery = Map.empty})
  RemoteRepository url -> do
    parsed <- inputStep (const (Url.parseUrl Url.Strict (TE.encodeUtf8 url)))
    decodedText "builtins.fetchGit" (Url.renderUrl parsed {Url.urlQuery = Map.delete "dir" (Url.urlQuery parsed)})

-- | The ref a remote's HEAD names, read as upstream's git scheme reads it
-- where the call names none: what the first line @git ls-remote --symref@
-- writes names, where that line is HEAD's ('lsRemoteHead'), git run as
-- upstream runs it there, in this process's directory and under its
-- environment, its standard input and error this process's, with only
-- the settings that hold it to the transports a fetch may use; and
-- @master@, under upstream's warning, where git gives no such line.  A
-- ref that is no UTF-8 is refused, as no argument of a program nova-nix
-- runs can hand git bytes that are none.
remoteHeadRef :: (MonadEval m) => Text -> m Text
remoteHeadRef url = do
  result <-
    runProgram
      ProgramRun
        { runName = "git",
          runArguments = gitTransportConfig ++ ["ls-remote", "--symref", url],
          runWithout = [],
          runWith = [],
          runInput = InheritedInput,
          runErrors = InheritedErrors
        }
  case (resultStatus result, lsRemoteHead (resultOutput result)) of
    (0, Just target) -> case TE.decodeUtf8' target of
      Right named -> pure named
      Left _ -> throwEvalError ("builtins.fetchGit: the HEAD of '" <> url <> "' names '" <> bytesToTextLossy target <> "', which is no UTF-8 and so no argument nova-nix can hand git")
    _ -> "master" <$ warnMessage ("could not read HEAD ref from repo at '" <> url <> "', using 'master'")

-- | What the first line @git ls-remote --symref@ writes names, as its
-- bytes, where that line is HEAD's, read as upstream reads one: @ref:@
-- and any spaces before a branch, or nothing before a commit, then that
-- target, which white space ends, then tabs and the name of the line's
-- ref.  White space is ASCII's alone, as upstream's reading has it: a
-- byte past ASCII is part of the target.
lsRemoteHead :: BS.ByteString -> Maybe BS.ByteString
lsRemoteHead output = do
  let line = BS.takeWhile (/= newline) output
      named = maybe line (BS.dropWhile (== space)) (BS.stripPrefix "ref:" line)
      (target, rest) = BS.break asciiSpace named
  reference <- BS.stripPrefix "\t" rest
  guard (not (BS.null target) && BS.dropWhile (== tab) reference == "HEAD")
  pure target
  where
    newline = 0x0A
    space = 0x20
    tab = 0x09
    asciiSpace byte = byte `elem` [0x20, 0x09, 0x0A, 0x0B, 0x0C, 0x0D]

-- | Strip every @.git@ entry (clone's own, and each submodule's) before the
-- tree is copied to the store.  Walked directly, not shelled out to
-- @find@\/@rm@: no @sh@ on a bare Windows install.
removeGitMetadata :: (MonadEval m) => Text -> Text -> m ()
removeGitMetadata _ctx = go
  where
    go dir = do
      entries <- listDirectory dir
      forM_ entries $ \(name, listedType) ->
        let path = dir <> "/" <> name
         in if name == ".git"
              then removeScratchDir path
              else do
                fileType <- entryFileType path listedType
                when (fileType == "directory") $ go path

-- | Parse a decimal from trusted git stdout (@rev-list --count@, @show
-- --format=%ct@); a failure means git itself misbehaved.
decodeDecimal :: (MonadEval m) => Text -> Text -> m Integer
decodeDecimal ctx t = case TR.decimal t of
  Right (n, rest) | T.null rest -> pure n
  _ -> throwEvalError (ctx <> ": expected a decimal integer from git, got " <> t)

-- | @builtins.fetchurl@ once 'fetchRequest' has read and checked its
-- argument: the path a pin names when the store holds it already; else
-- the URL downloaded under the name, its hash held to the pin.
fetchUrlSimple :: (MonadEval m) => Text -> Maybe BS.ByteString -> Text -> m NixValue
fetchUrlSimple url pin name = do
  held <- heldPinnedPath name FlatIngestion Set.empty pin
  case held of
    Just storePath -> pure (storePathString storePath)
    Nothing -> do
      -- The body is read whole.  The pin, when one was given, is checked
      -- against the whole download, which is never retried for a
      -- mismatch, before the bytes are stored at the canonical
      -- fixed-output path.
      storePath <- fetchFileToStore url name ((\expected -> (expected, fetchHashMismatch url expected)) <$> pin) >>= either throwEvalError pure
      pure (storePathString storePath)

-- | Upstream's early exit for a fetch or a @builtins.path@ a sha256 pins:
-- the path the pin names, when the store holds it already, which is then
-- the result, nothing downloaded, read or written.  The path is made from
-- the pin and the references of what is copied, none for a fetch, as
-- upstream makes it ('makeFixedOutputPathWithReferences'), and refused in
-- its words before anything is asked when it cannot be.
-- @builtins.path@'s (@addPath@ in primops.cc) asks whether the path is
-- valid in every release.  A fetch's did at 2.24.9 (@fetch@ in
-- fetchTree.cc); 2.34.9 ensures the path instead (@fetch@ in
-- fetchTree.cc): a valid one returns at once (@Store::ensurePath@ in
-- build\/entry-points.cc), and one the store lacks is substituted where a
-- substituter has it, by a daemon, which is not read-only (the
-- @EnsurePath@ case of @performOp@ in daemon.cc), or refused by a local
-- store in read-only mode (@PathSubstitutionGoal::init@ in
-- substitution-goal.cc) and then downloaded.  nova-nix downloads it.
heldPinnedPath :: (MonadEval m) => Text -> FileIngestionMethod -> Set.Set StorePath -> Maybe BS.ByteString -> m (Maybe Text)
heldPinnedPath _ _ _ Nothing = pure Nothing
heldPinnedPath name method refs (Just pin) = do
  sp <- either throwEvalError pure (makeFixedOutputPathWithReferences name "sha256" method pin refs)
  held <- pinnedFetchHeld sp
  pure (if held then Just (storePathToText defaultStoreDir sp) else Nothing)

-- | Upstream's pure-mode rule for @fetchurl@ and @fetchTarball@
-- (fetchTree.cc): without a @sha256@ the fetch is refused, since its
-- result would be whatever the network answers today.
requireFetchPin :: (MonadEval m) => Text -> Maybe BS.ByteString -> m ()
requireFetchPin who pin = do
  policy <- evalPolicy
  when (epPureEval policy && isNothing pin) $
    throwEvalError ("in pure evaluation mode, '" <> who <> "' requires a 'sha256' argument")

-- | The store name of a fetched URL with no name given, as upstream Nix
-- names one: what follows the whole URL's last @/@ once trailing ones but
-- the first character are dropped, a query or fragment included, so the
-- fixed-output path agrees with upstream's.
urlBaseName :: Text -> Text
urlBaseName url = T.takeWhileEnd (/= '/') trimmed
  where
    trimmed = case T.uncons url of
      Just (start, rest) -> T.cons start (T.dropWhileEnd (== '/') rest)
      Nothing -> url

-- | Upstream's refusal of a fetch whose content has another SHA-256 hash
-- than its pin (@fetch@ in fetchTree.cc), each hash in nix32 after
-- its algorithm.
fetchHashMismatch :: Text -> BS.ByteString -> BS.ByteString -> Text
fetchHashMismatch url expected got =
  "hash mismatch in file downloaded from '"
    <> url
    <> "':\n  specified: sha256:"
    <> Nix32.encode expected
    <> "\n  got:       sha256:"
    <> Nix32.encode got

-- | Decode a sha256 pin to raw bytes as upstream's @newHashAllowEmpty@
-- with SHA-256 reads it (hash.cc): SRI, prefixed or bare, a spelling that
-- carries its own tag naming sha256, or empty, the digest whose every byte is
-- zero, with upstream's warning.
decodeSha256Pin :: (MonadEval m) => Text -> m BS.ByteString
decodeSha256Pin s = snd <$> newHashAllowEmpty (Just "sha256") s

-- ---------------------------------------------------------------------------
-- Builtin implementations - derivation construction
-- ---------------------------------------------------------------------------

-- | Resolve an input derivation's modulo hash (hex) for the ATerm substitution
-- 'toATermForHash' performs.  The drv-hash cache is populated bottom-up as each
-- derivation is evaluated, so an in-session input hits directly.  A miss - a
-- cross-session reference, or a path fabricated by @builtins.appendContext@ -
-- reads the input @.drv@ from the store and recurses, exactly as upstream
-- @hashDerivationModulo@ does.  A miss whose @.drv@ cannot be read (pure
-- evaluation, or a @.drv@ absent from the store) fails loudly: a divergent
-- derivation hash is never emitted from a guessed input hash.  Reading the
-- store is an effect, so hashing a dependent derivation is an IO-evaluator
-- capability - pure evaluation, which cannot read the store, cannot do it.
resolveInputModulo :: (MonadEval m) => (StorePath, [Text]) -> m (Text, [Text])
resolveInputModulo (sp, outs) = do
  let inputPathText = storePathToText defaultStoreDir sp
  cached <- lookupDrvHash inputPathText
  case cached of
    Just hex -> pure (hex, outs)
    Nothing -> do
      mDrv <- readStoreDerivation sp
      case mDrv of
        Just (Right inputDrv) -> do
          hex <- derivationModuloHex inputDrv
          cacheDrvHash inputPathText hex
          pure (hex, outs)
        Just (Left refusal) -> throwEvalError refusal
        Nothing ->
          throwEvalError
            ( "derivation: cannot compute the input-derivation modulo hash for "
                <> inputPathText
                <> " - it was not evaluated in this session and its .drv is not "
                <> "readable from the store (dependent-derivation hashing needs the IO evaluator)"
            )

-- | The derivation-modulo hash (hex) of a derivation, matching upstream
-- @hashDerivationModulo@: a fixed-output derivation hashes the
-- @fixed:out:\<algo\>:\<hash\>:\<path\>@ form; an input-addressed derivation
-- substitutes each input's modulo hash into its ATerm and hashes that.  These
-- are the same two rules 'builtinDerivationStrict' applies when it first
-- computes a derivation's hash, so a store-read input yields the value it had
-- in-session.  A derivation whose outputs make no kind of derivation is
-- refused in upstream's words, and one whose outputs are floating
-- content-addressed or impure is refused too, as it has no hash until it is
-- built ('Nix.Derivation.fixedOutputModulo').
derivationModuloHex :: (MonadEval m) => Derivation -> m Text
derivationModuloHex drv =
  either throwEvalError pure (fixedOutputModulo drv) >>= \case
    Just modulo -> pure (bytesToHexText modulo)
    Nothing -> do
      inputSubst <- inputModuloHashes (drvInputDrvs drv)
      pure (bytesToHexText (inputAddressedModulo inputSubst drv))

-- | The modulo hash (hex) of each input derivation, with the outputs taken
-- from it, in path order, as 'Nix.Derivation.inputAddressed' and
-- 'toATermForHash' take them ('resolveInputModulo').
inputModuloHashes :: (MonadEval m) => Map StorePath [Text] -> m [(Text, [Text])]
inputModuloHashes = mapM resolveInputModulo . Map.toList

-- | The derivation a @.drv@ path names, from this session or the store.
-- A file the store holds that is not a derivation nova-nix reads fails
-- as upstream's read of it fails: with the parser's refusal, and for a
-- file that breaks the format of a derivation, the path before it
-- ('Nix.Derivation.readStoredDerivation').  A path in neither place fails
-- with a message saying so.
derivationAt :: (MonadEval m) => StorePath -> m Derivation
derivationAt sp = derivationRead sp >>= either throwEvalError pure

-- | 'derivationAt', with the failure as a value.
derivationRead :: (MonadEval m) => StorePath -> m (Either Text Derivation)
derivationRead sp = do
  session <- lookupSessionDrv sp
  case session of
    Just recorded -> pure recorded
    Nothing ->
      fromMaybe
        ( Left
            ( "derivation: cannot read "
                <> storePathToText defaultStoreDir sp
                <> " - it was not evaluated in this session and its .drv is not "
                <> "readable from the store"
            )
        )
        <$> readStoreDerivation sp

-- | The filesystem closure of the @.drv@ files an all-outputs context
-- names, as upstream's derivation primitive takes it for each: every
-- @.drv@ reachable through @inputDrvs@, every source in their @inputSrcs@,
-- and the references of each source, which are the ones this session
-- recorded when it wrote it, or else the store's ('storeReferences'),
-- with the derivation read for each @.drv@ in it, by its path, so a
-- caller that wants them does not read each twice.  Each @.drv@ is checked
-- and read as the walk reaches it.  One that is not valid is refused at
-- once, as upstream refuses it, @path \'...\' is not valid@ with the path
-- as the caller names it (the first argument), and one that
-- cannot be read ends the walk along its inputs, which are not known, and
-- fails the closure once the walk is done: with the failure of the first
-- such @.drv@ in the order of the base names, as upstream's reads of them
-- after its walk report it.  So a path that is not valid is reported
-- before any read failure.
closureDerivations :: (MonadEval m) => (StorePath -> Text) -> [StorePath] -> m (Set.Set StorePath, Map StorePath Derivation)
closureDerivations named roots = do
  (seen, found) <- go Set.empty Map.empty roots
  (,) seen <$> traverse (either throwEvalError pure) found
  where
    go !seen !found [] = pure (seen, found)
    go !seen !found (sp : rest)
      | Set.member sp seen = go seen found rest
      | ".drv" `T.isSuffixOf` spName sp = do
          valid <- drvPathValid sp
          unless valid (throwEvalError ("path '" <> named sp <> "' is not valid"))
          result <- derivationRead sp
          let inputs = either (const []) (\drv -> Map.keys (drvInputDrvs drv) ++ drvInputSrcs drv) result
          go (Set.insert sp seen) (Map.insert sp result found) (inputs ++ rest)
      | otherwise = do
          refs <- storeReferences sp >>= either throwEvalError pure
          go (Set.insert sp seen) found (Set.toList refs ++ rest)

-- | Eager derivation computation - @builtins.derivationStrict@.  Forces all
-- input attrs into env vars (under @__structuredAttrs@, into the one
-- @__json@ entry), content-hashes, and returns upstream's result
-- set: @drvPath@ and one attribute per output holding that output's path,
-- each carrying its store context.
-- The @derivation@ wrapper ("Nix.Builtins") reaches this only through
-- @outPath@ and @drvPath@, so forcing a derivation to WHNF never runs it.
builtinDerivationStrict :: (MonadEval m) => NixValue -> m NixValue
builtinDerivationStrict (VAttrs attrs) = do
  -- Extract required attributes.  The name and system are Text (they feed
  -- store-path and platform machinery); the builder stays raw bytes - it
  -- lands byte-exact in the ATerm's builder field.
  -- prim_derivationStrict names the attribute outside the line its
  -- forceStringNoCtx adds.
  let nameTrace =
        traceIfPresent attrs "name" "while evaluating the derivation attribute 'name'"
          . traceIfPresent attrs "name" "while evaluating the `name` attribute passed to builtins.derivationStrict"
  -- Read with forceStringNoCtx (prim_derivationStrict in primops.cc): a
  -- string with no context, never a value coerced to one.  An absent name
  -- is getAttr's refusal.
  drvName <-
    nameTrace $
      attrSetLookup "name" attrs >>= \case
        Nothing -> missingAttr "in the attrset passed as argument to builtins.derivationStrict" "name"
        Just thunk -> decodedText "derivation" =<< structuredStringValue RefuseContext =<< force thunk
  -- The name becomes the store-path name of the .drv and of every output,
  -- so it must satisfy the store-path name rules.  The path constructors
  -- re-check what they build; this early check reports the offending
  -- FIELD rather than a composed path name.
  case checkStorePathName drvName of
    Left err ->
      throwEvalError ("invalid derivation name: " <> storePathNameUpstreamText err <> ". Please pass a different 'name'.")
    Right () -> pure ()
  passing <-
    addErrorTrace "while evaluating the `__structuredAttrs` attribute passed to builtins.derivationStrict" $
      attrPassingOf attrs
  -- __ignoreNulls: when true, null-valued attrs are dropped from the
  -- derivation env (stdenv.mkDerivation sets it); when absent or false,
  -- null coerces to "" like any other coerceMore value - C++ Nix semantics.
  nulls <-
    attrSetLookup ignoreNullsFlag attrs >>= \case
      Nothing -> pure KeepNullAttrs
      Just thunk ->
        addErrorTrace "while evaluating the `__ignoreNulls` attribute passed to builtins.derivationStrict" $ do
          ignore <- force thunk >>= expectBool
          pure (if ignore then IgnoreNullAttrs else KeepNullAttrs)
  let fieldContext = "derivation \"" <> drvName <> "\""
  attrsInOrder <- Map.toAscList . Map.delete ignoreNullsFlag <$> attrSetToMap attrs
  -- Each attribute is one environment entry, or one member of a single
  -- JSON object under __json for a structured derivation.  The
  -- derivation's attributes, which its options are read from, are those
  -- members, and otherwise what the environment holds, which is structured
  -- attributes too when an attribute named __json set them: upstream reads
  -- that attribute's JSON as it passes it, refusing JSON it cannot read
  -- under the attribute's line.  The per-output env vars ($out, ...) are
  -- added below in both modes.
  (drvEnvPairs, optionAttrs, fields) <- case passing of
    PassAsEnvironment -> do
      (entries, passed) <- derivationPass drvName nulls (readEnvEntry drvName) attrsInOrder
      held <- either (unreadableJson drvName) pure (environmentAttrs entries)
      pure (Map.toList entries, held, passed)
    PassAsStructuredAttrs -> do
      (members, passed) <- derivationPass drvName nulls (readStructuredEntry drvName fieldContext) attrsInOrder
      pure ([(structuredAttrsKey, encodeStructuredAttrs (StructuredAttrs members))], AttrsInJson (JsonObject members), passed)

  let fullContext = dfContext fields
      builtInputDrvs = extractInputDrvs fullContext
      allOutputRefs = extractAllOutputRefs fullContext
  -- All-outputs (DrvDeep) references - e.g. an embedded @dep.drvPath@ - add
  -- the referenced .drv's whole closure, as upstream's derivationStrict
  -- does: every path in it to inputSrcs, every .drv in it to inputDrvs with
  -- ALL its output names.  Merged in BEFORE drvRefs and the modulo
  -- substitution so both the dependent's own .drv hash and its output paths
  -- account for the reference.  A .drv that neither this session nor the
  -- store can give fails the evaluation: a dropped reference would
  -- under-hash the dependent.
  (deepClosure, deepDerivations) <- closureDerivations (storePathToText defaultStoreDir) allOutputRefs
  let deepInputDrvs = Map.map (map doName . drvOutputs) deepDerivations
  -- Upstream checks both once its pass and the closure are done, the
  -- builder first, and an empty one counts as absent
  -- (derivationStrictInternal in primops.cc).
  let requiredField key value = case value of
        Just bytes | not (BS.null bytes) -> pure bytes
        _ -> throwEvalError ("required attribute '" <> key <> "' missing")
  builder <- requiredField builderAttr (dfBuilder fields)
  system <- decodedText fieldContext =<< requiredField systemAttr (dfSystem fields)
  -- A name ending in .drv names a derivation file, which only a
  -- text-hashed derivation with the one output out makes; upstream
  -- refuses the name for any other, next (derivationStrictInternal in
  -- primops.cc).  Text hashing takes the dynamic-derivations feature, which
  -- the attributes' pass refuses, so every such name is refused here.
  when (drvExtension `T.isSuffixOf` drvName) $
    throwEvalError ("derivation names are allowed to end in '" <> drvExtension <> "' only if they produce a single derivation file")
  let outputNames = NE.toList (dfOutputs fields)
      inputDrvs = Map.unionWith (++) builtInputDrvs deepInputDrvs
      inputSrcs = Set.toList (Set.fromList (extractInputSrcs fullContext) <> deepClosure)
      platform = textToPlatform system
      baseEnv = Map.fromList drvEnvPairs
      -- Build a Derivation sharing this call's inputs/platform/builder/args.
      mkDrv outs env =
        Derivation
          { drvOutputs = outs,
            drvInputDrvs = inputDrvs,
            drvInputSrcs = inputSrcs,
            drvPlatform = platform,
            drvBuilder = builder,
            drvArgs = dfArgs fields,
            drvEnv = env
          }
      -- An output carrying only its name, for 'inputAddressed' to fill in.
      pendingOutput name = DerivationOutput name maskedOutputPath "" ""

  -- Fixed-output derivations (fetchurl etc.) are content-addressed and hash
  -- via the @fixed:out:@ scheme; input-addressed derivations recurse through
  -- the modulo hashes of their inputs.
  mFixed <- traverse (fixedOutputOf fields) (dfOutputHash fields)

  -- Upstream reads an input-addressed derivation's options as it fills in
  -- the output paths, before it names any of them, and refuses one of the
  -- wrong type under a line naming the attribute.  A fixed-output
  -- derivation's are read only once a store registers it or a build
  -- starts.
  case (mFixed, derivationOptions optionAttrs) of
    (Nothing, Left refusal) -> addErrorTrace (attributeContext refusal) (throwEvalError (valueRefusal refusal))
    _ -> pure ()

  -- Each output name composes into a store-path name (drvName-<output>)
  -- and names the on-disk location the builder later clears and moves
  -- onto, so it must satisfy the same store-path name rules.  Upstream
  -- refuses such a name when it builds the output's path, past its pass
  -- and its presence checks.
  forM_ outputNames $ \outName ->
    case checkStorePathName outName of
      Left err ->
        throwEvalError
          ( "derivation \""
              <> drvName
              <> "\": invalid derivation output name '"
              <> outName
              <> "': "
              <> storePathNameReasonText (spneReason err)
          )
      Right () -> pure ()

  -- Path construction returns Left on a name the store rules reject; the
  -- field checks above make that unreachable here except through
  -- composition (drvName <> ".drv", drvName-output past the length cap),
  -- which only the constructors see, and which they refuse in upstream's
  -- words, naming the path.
  (file, moduloHash) <- case mFixed of
    Just (foAlgo, foMethod, foDigest) -> do
      foPath <- storePathOrThrow (makeFixedOutputPath drvName foAlgo foMethod foDigest)
      let foPathText = storePathToText defaultStoreDir foPath
          algoField = fileIngestionPrefix foMethod <> foAlgo
          foHashHex = bytesToHexText foDigest
          foModulo =
            sha256Digest
              (TE.encodeUtf8 ("fixed:out:" <> algoField <> ":" <> foHashHex <> ":" <> foPathText))
      file <-
        storePathOrThrow . drvFile drvName $
          mkDrv
            [DerivationOutput "out" foPath algoField foHashHex]
            (Map.insert "out" (TE.encodeUtf8 foPathText) baseEnv)
      pure (file, foModulo)
    Nothing -> do
      inputSubst <- inputModuloHashes inputDrvs
      file <- storePathOrThrow (inputAddressed drvName inputSubst (mkDrv (map pendingOutput outputNames) baseEnv))
      -- The unmasked modulo hash (real outputs, inputs substituted), cached
      -- for when this derivation is itself an input to another.
      pure (file, sha256Digest (toATermForHash False (Just inputSubst) (drvFileDerivation file)))

  -- The .drv's bytes are rendered once, as upstream's writeDerivation hashes
  -- and writes the one unparse.  They are recorded whole so the build driver
  -- can materialize the entire input-.drv closure before building; bottom-up
  -- eval guarantees every transitive input is recorded by the time a
  -- dependent is.
  let drvSP = drvFilePath file
      drvPathText = storePathToText defaultStoreDir drvSP
  cacheDrvHash drvPathText (bytesToHexText moduloHash)
  recordDrvAterm drvPathText (drvFileATerm file)

  -- drvPath carries the whole derivation (upstream's DrvDeep); an output
  -- path carries that one output of it.
  let drvPathCtx = StringContext (Set.singleton (SCAllOutputs drvSP))
      outPathCtx outName = StringContext (Set.singleton (SCDrvOutput drvSP outName))
      outputEntry output =
        (doName output, VStr (TE.encodeUtf8 (storePathToText defaultStoreDir (doPath output))) (outPathCtx (doName output)))
  valuesSet SetDerivationStrict . Map.fromList $
    ("drvPath", VStr (TE.encodeUtf8 drvPathText) drvPathCtx) : map outputEntry (drvOutputs (drvFileDerivation file))
builtinDerivationStrict other =
  expectedFailure "a set" other

-- | Upstream's refusal of a @__json@ attribute that is not JSON, in a
-- derivation that passes its attributes through its environment, under
-- the line naming that attribute and its derivation, given the JSON
-- library's words.
unreadableJson :: (MonadEval m) => Text -> Text -> m a
unreadableJson drvName reason =
  addErrorTrace (derivationAttrTrace drvName structuredAttrsKey) $
    throwEvalError ("cannot process " <> structuredAttrsKey <> " attribute: " <> reason)

-- | The output of a derivation whose pass read an @outputHash@, as
-- upstream's derivationStrict makes a fixed-output one
-- (@derivationStrictInternal@ in primops.cc): its outputs must be @out@
-- alone, and the hash is read with 'newHashAllowEmpty' under the algorithm
-- @outputHashAlgo@ names, so the hash's own tag decides when that names
-- none upstream knows.  Returns the algorithm, the method the pass read
-- from @outputHashMode@, flat when it read none, and the digest.
fixedOutputOf :: (MonadEval m) => DrvFields -> BS.ByteString -> m (Text, FileIngestionMethod, BS.ByteString)
fixedOutputOf fields rawHash = do
  unless (dfOutputs fields == "out" :| []) $
    throwEvalError "multiple outputs are not supported in fixed-output derivations"
  ohash <- decodedText "derivation: outputHash" rawHash
  (algo, digest) <- newHashAllowEmpty (dfOutputHashAlgo fields) ohash
  pure (algo, fromMaybe FlatIngestion (dfOutputHashMode fields), digest)

-- | Whether a derivation leaves its null attributes out (@__ignoreNulls@).
data NullAttrs = KeepNullAttrs | IgnoreNullAttrs

-- | The attribute choosing whether null attributes are left out.  Upstream
-- reads it before its pass and leaves it out of the pass.
ignoreNullsFlag :: Text
ignoreNullsFlag = "__ignoreNulls"

-- | The attributes derivationStrict reads at their keys.
argsAttr, builderAttr, contentAddressedAttr, impureAttr, outputHashAttr, outputHashAlgoAttr, outputHashModeAttr, outputsAttr, systemAttr :: Text
argsAttr = "args"
builderAttr = "builder"
contentAddressedAttr = "__contentAddressed"
impureAttr = "__impure"
outputHashAttr = "outputHash"
outputHashAlgoAttr = "outputHashAlgo"
outputHashModeAttr = "outputHashMode"
outputsAttr = "outputs"
systemAttr = "system"

-- | What derivationStrict's pass does with an attribute once it is forced.
data DrvAttrUse
  = -- | @args@: the builder's command line, in neither the environment nor
    -- the JSON object.
    CommandLine
  | -- | @__contentAddressed@ or @__impure@: a Boolean that, when true,
    -- asks for a kind of derivation the named experimental feature
    -- allows, which nova-nix does not have.  In neither the environment
    -- nor the JSON object.
    FeatureRequest !ExperimentalFeature
  | -- | An environment entry or JSON member, which may also be read as one
    -- of the derivation's fields.
    Entry !DrvEntryRole

-- | The field of a derivation an entry is read as, at its key.
data DrvEntryRole = BuilderEntry | SystemEntry | OutputsEntry | FixedOutputEntry !FixedOutputField | PlainEntry

-- | An attribute that says what a fixed-output derivation's output is.
data FixedOutputField = OutputHashField | OutputHashAlgoField | OutputHashModeField

-- | The use of the attribute at a key.
drvAttrUse :: Text -> DrvAttrUse
drvAttrUse key
  | key == argsAttr = CommandLine
  | key == contentAddressedAttr = FeatureRequest caDerivationsFeature
  | key == impureAttr = FeatureRequest impureDerivationsFeature
  | key == builderAttr = Entry BuilderEntry
  | key == systemAttr = Entry SystemEntry
  | key == outputsAttr = Entry OutputsEntry
  | key == outputHashAttr = Entry (FixedOutputEntry OutputHashField)
  | key == outputHashAlgoAttr = Entry (FixedOutputEntry OutputHashAlgoField)
  | key == outputHashModeAttr = Entry (FixedOutputEntry OutputHashModeField)
  | otherwise = Entry PlainEntry

-- | What derivationStrict's pass has read of a derivation's fields: the
-- context every entry and argument carries, the builder, the system, the
-- outputs, the builder's arguments, and the fixed-output hash, its
-- algorithm and its mode.  The outputs are @out@ until an @outputs@
-- attribute names others, as upstream's set starts.  The hash is the
-- string its attribute was read as, an empty one included: a derivation
-- whose pass reads one is fixed-output, as upstream's is
-- (@derivationStrictInternal@ in primops.cc).  The algorithm is one
-- upstream knows, or none.  The mode is the method an @outputHashMode@
-- names, read in the pass whether or not the derivation is fixed-output, as
-- upstream's @handleHashMode@ reads it.
data DrvFields = DrvFields
  { dfContext :: !StringContext,
    dfBuilder :: !(Maybe BS.ByteString),
    dfSystem :: !(Maybe BS.ByteString),
    dfOutputs :: !(NonEmpty Text),
    dfArgs :: ![BS.ByteString],
    dfOutputHash :: !(Maybe BS.ByteString),
    dfOutputHashAlgo :: !(Maybe Text),
    dfOutputHashMode :: !(Maybe FileIngestionMethod)
  }

-- | Upstream's one pass over a derivation's attributes
-- (@derivationStrictInternal@ in primops.cc at 2.36.0), given in name
-- order: under @__ignoreNulls@ each is forced and a null one left out,
-- @args@ is read as the builder's command line, @__contentAddressed@ and
-- @__impure@ are refused when true, and every other one is read by the
-- mode's reader into its entry and any field it is at the key of.  The
-- reader takes the attribute as its cell, since upstream's forces it
-- inside the coercion or the JSON writer it reads it with.  Each
-- attribute is processed under upstream's line naming it, and a failure
-- fails the whole derivation, so the first attribute by name that fails is
-- the failure, whatever a later one holds.
derivationPass ::
  (MonadEval m) =>
  Text ->
  NullAttrs ->
  (DrvEntryRole -> Text -> Thunk -> DrvFields -> m (Maybe entry, DrvFields)) ->
  [(Text, Thunk)] ->
  m (Map Text entry, DrvFields)
derivationPass drvName nulls readEntry = foldM step (Map.empty, initial)
  where
    initial = DrvFields mempty Nothing Nothing ("out" :| []) [] Nothing Nothing Nothing
    step (!entries, !fields) (key, thunk) = addErrorTrace (derivationAttrTrace drvName key) $ do
      leftOut <- case nulls of
        IgnoreNullAttrs -> isNullVal <$> force thunk
        KeepNullAttrs -> pure False
      if leftOut
        then pure (entries, fields)
        else case drvAttrUse key of
          CommandLine -> do
            val <- force thunk
            (,) entries <$> readCommandLine val fields
          FeatureRequest feature -> do
            requested <- forceBool thunk
            when requested $ throwReadRefusal (NeedsFeature feature Nothing)
            pure (entries, fields)
          Entry role -> do
            (entry, updated) <- readEntry role key thunk fields
            pure (maybe entries (\e -> Map.insert key e entries) entry, updated)

-- | @args@, each element coerced as an environment entry is
-- (@derivationStrictInternal@ in primops.cc).  A path in it (stdenv's
-- ./default-builder.sh, say) is copied into the store, and its store path
-- reaches inputSrcs through the context.
readCommandLine :: (MonadEval m) => NixValue -> DrvFields -> m DrvFields
readCommandLine val fields = case val of
  VList cl -> do
    parts <- listThunks cl >>= mapM (coerceToStoreString . force)
    pure fields {dfArgs = map fst parts, dfContext = dfContext fields <> foldMap snd parts}
  _ -> expectedFailure "a list" val

-- | An entry of a derivation that passes its attributes through its
-- environment: the string upstream's @coerceToString@ makes of the value
-- with @coerceMore@, a path copied to the store, whose bytes flow
-- byte-exact into the ATerm env section (and its hash).  That string is
-- the builder, the system, the outputs or a fixed-output field at those
-- keys, the outputs split at whitespace (@derivationStrictInternal@ in
-- primops.cc), so an @outputHash@ that is not a string is the string it
-- coerces to.
readEnvEntry :: (MonadEval m) => Text -> DrvEntryRole -> Text -> Thunk -> DrvFields -> m (Maybe BS.ByteString, DrvFields)
readEnvEntry drvName role _ thunk fields = do
  (bytes, ctx) <- coerceToStoreString (force thunk)
  let entered = fields {dfContext = dfContext fields <> ctx}
  updated <- case role of
    BuilderEntry -> pure entered {dfBuilder = Just bytes}
    SystemEntry -> pure entered {dfSystem = Just bytes}
    OutputsEntry -> do
      outputs <- checkedOutputs =<< traverse (decodedText "derivation") (outputTokens bytes)
      pure entered {dfOutputs = outputs}
    FixedOutputEntry field -> withFixedOutputField drvName field bytes entered
    PlainEntry -> pure entered
  pure (Just bytes, updated)

-- | An entry of a structured derivation: a member of its JSON object,
-- converted as @builtins.toJSON@ converts it (upstream calls the same
-- @printValueAsJSON@), with the builder (and its context), the system,
-- the outputs and the fixed-output fields read as strings at their keys,
-- never as values coerced to them (@derivationStrictInternal@ in
-- primops.cc).  The attribute that chooses structured attributes has no
-- member.
readStructuredEntry :: (MonadEval m) => Text -> Text -> DrvEntryRole -> Text -> Thunk -> DrvFields -> m (Maybe Json, DrvFields)
readStructuredEntry drvName fieldContext role key thunk fields
  | key == structuredAttrsFlag = pure (Nothing, fields)
  | otherwise = do
      (json, ctx) <- valueToJSON (force thunk)
      val <- force thunk
      let entered = fields {dfContext = dfContext fields <> ctx}
      updated <- case role of
        BuilderEntry -> (\bytes -> entered {dfBuilder = Just bytes}) <$> structuredStringValue AllowContext val
        SystemEntry -> (\bytes -> entered {dfSystem = Just bytes}) <$> structuredStringValue RefuseContext val
        OutputsEntry -> case val of
          VList cl -> do
            outputs <- checkedOutputs =<< (listThunks cl >>= mapM (structuredOutputName fieldContext))
            pure entered {dfOutputs = outputs}
          _ -> expectedFailure "a list" val
        FixedOutputEntry field -> structuredStringValue RefuseContext val >>= \bytes -> withFixedOutputField drvName field bytes entered
        PlainEntry -> pure entered
      when (Set.member key structuredDisabledChecks) $
        warnMessage (disabledByStructuredAttrs drvName key)
      pure (Just json, updated)

-- | A fixed-output field read from its attribute's string.  The algorithm
-- is read as upstream's derivation primitive reads it ('knownHashAlgo'),
-- and the mode with 'outputHashModeMethod', which refuses one it does not
-- take.
withFixedOutputField :: (MonadEval m) => Text -> FixedOutputField -> BS.ByteString -> DrvFields -> m DrvFields
withFixedOutputField drvName field bytes fields = case field of
  OutputHashField -> pure fields {dfOutputHash = Just bytes}
  OutputHashAlgoField -> (\algo -> fields {dfOutputHashAlgo = algo}) <$> refusing (knownHashAlgo bytes)
  OutputHashModeField -> (\method -> fields {dfOutputHashMode = Just method}) <$> refusing (outputHashModeMethod drvName bytes)

-- | The method an @outputHashMode@ names, as upstream reads it: @nar@, and
-- @recursive@ as its older name, hash a NAR, and @flat@ the file's bytes.
-- @text@ and @git@ are modes upstream knows too but needs the
-- @dynamic-derivations@ and @git-hashing@ experimental features for, which
-- nova-nix does not implement, so each is refused for its feature, @text@
-- with the reason upstream gives, which names the derivation.
outputHashModeMethod :: Text -> BS.ByteString -> Either Refusal FileIngestionMethod
outputHashModeMethod drvName mode = case mode of
  "nar" -> Right NarIngestion
  "recursive" -> Right NarIngestion
  "flat" -> Right FlatIngestion
  "text" -> Left (NeedsFeature dynamicDerivationsFeature (Just ("text-hashed derivation '" <> drvName <> "', outputHashMode = \"text\"")))
  "git" -> Left (NeedsFeature gitHashingFeature Nothing)
  _ -> Left (Stated ("invalid value '" <> bytesToTextLossy mode <> "' for 'outputHashMode' attribute"))

-- | The algorithm a name names, as upstream's derivation primitive reads an
-- output's: one of the four nova-nix hashes with, none for a name upstream
-- does not know, and for @blake3@ the refusal of the experimental feature
-- it needs.
knownHashAlgo :: BS.ByteString -> Either Refusal (Maybe Text)
knownHashAlgo bytes = case TE.decodeUtf8' bytes of
  Left _ -> Right Nothing
  Right algo -> (algo <$) <$> parseHashAlgoOpt algo

-- | Upstream's @handleOutputs@ (primops.cc): the names in order, a repeated
-- name and the name drvPath refused, as the result set already carries a
-- drvPath, then an empty list.
checkedOutputs :: (MonadEval m) => [Text] -> m (NonEmpty Text)
checkedOutputs names = do
  foldM_ checkOutputName Set.empty names
  maybe (throwEvalError "derivation cannot have an empty set of outputs") pure (NE.nonEmpty names)
  where
    checkOutputName seen outName
      | Set.member outName seen = throwEvalError ("duplicate derivation output '" <> outName <> "'")
      | outName == "drvPath" = throwEvalError "invalid derivation output name 'drvPath'"
      | otherwise = pure (Set.insert outName seen)

-- | The output names an environment's @outputs@ entry holds: its bytes
-- split at the separators of upstream's @tokenizeString@ (util.hh at
-- 2.24.9, strings.hh at 2.36.0), empty pieces dropped.
outputTokens :: BS.ByteString -> [BS.ByteString]
outputTokens = filter (not . BS.null) . BS.splitWith (`BS.elem` tokenSeparators)
  where
    tokenSeparators = BC.pack " \t\n\r"

-- | How a derivation hands its attributes to the builder.
data AttrPassing
  = -- | One environment variable per attribute, each coerced to a string.
    PassAsEnvironment
  | -- | @__structuredAttrs = true@: one JSON object under @__json@, so an
    -- attribute may be a set or a list (upstream's @jsonObject@ branch of
    -- @derivationStrictInternal@, primops.cc at 2.24.9).
    PassAsStructuredAttrs

-- | The attribute choosing structured attributes.  It is not itself one of
-- them: upstream leaves it out of the JSON object.
structuredAttrsFlag :: Text
structuredAttrsFlag = "__structuredAttrs"

-- | Upstream reads @__structuredAttrs@ before any other attribute and as a
-- boolean, whatever @__ignoreNulls@ says, refusing anything else with
-- @forceBool@'s message.
attrPassingOf :: (MonadEval m) => AttrSet -> m AttrPassing
attrPassingOf attrs =
  attrSetLookup structuredAttrsFlag attrs >>= \case
    Nothing -> pure PassAsEnvironment
    Just thunk -> do
      structured <- force thunk >>= expectBool
      pure (if structured then PassAsStructuredAttrs else PassAsEnvironment)

-- | Whether a string read without coercion may carry context: one
-- upstream reads with @forceString@, such as a structured derivation's
-- builder, may; one it reads with @forceStringNoCtx@ (eval.cc), such as a
-- derivation's name or a regex, may not.
data StringContextRule = AllowContext | RefuseContext

-- | A string as upstream's @forceString@ reads it: a string, never a
-- value coerced to one.  Under 'RefuseContext' it is read as
-- @forceStringNoCtx@ reads it, and a string with context is refused in
-- that function's words, which name the first element of the context as
-- 2.36.0 displays it.
structuredStringValue :: (MonadEval m) => StringContextRule -> NixValue -> m BS.ByteString
structuredStringValue rule val = case (val, rule) of
  (VStr s ctx, RefuseContext)
    | Just shown <- firstContextDisplayed ctx ->
        throwEvalError ("the string '" <> bytesToTextLossy s <> "' is not allowed to refer to a store path (such as '" <> shown <> "')")
  (VStr s _, _) -> pure s
  (other, _) ->
    expectedFailure "a string" other

-- | An attribute name a program computes, read as upstream reads every
-- one, with @forceStringNoCtx@ (eval.cc): a string, never a value coerced to
-- one, and one with no context.  The text names the reader in an invalid
-- UTF-8 refusal, which upstream, holding bytes, never makes.
attrNameOf :: (MonadEval m) => Text -> NixValue -> m Text
attrNameOf reader = structuredStringValue RefuseContext >=> decodedText reader

-- | An element of a structured derivation's @outputs@ list: a string
-- without context, where the environment would coerce it.
structuredOutputName :: (MonadEval m) => Text -> Thunk -> m Text
structuredOutputName fieldContext thunk =
  force thunk >>= structuredStringValue RefuseContext >>= decodedText fieldContext

-- | Reference and size checks that a structured derivation takes from
-- @outputChecks@ instead; upstream warns when one is set at the top level.
structuredDisabledChecks :: Set.Set Text
structuredDisabledChecks =
  Set.fromList
    ["allowedReferences", "allowedRequisites", "disallowedReferences", "disallowedRequisites", "maxSize", "maxClosureSize"]

-- | Upstream's warning for a 'structuredDisabledChecks' attribute.
disabledByStructuredAttrs :: Text -> Text -> Text
disabledByStructuredAttrs drvName key =
  "In a derivation named '"
    <> drvName
    <> "', 'structuredAttrs' disables the effect of the derivation attribute '"
    <> key
    <> "'; use 'outputChecks.<output>."
    <> key
    <> "' instead"

-- | Upstream's line of context for a failure processing one attribute of
-- a derivation's argument set (derivationStrictInternal, primops.cc at
-- 2.24.9).
derivationAttrTrace :: Text -> Text -> Text
derivationAttrTrace drvName key = "while evaluating attribute '" <> key <> "' of derivation '" <> drvName <> "'"

-- | Run the action with a line of context when the attribute is present,
-- and as it is when it is absent, which leaves a missing attribute's
-- refusal unadorned.
traceIfPresent :: (MonadEval m) => AttrSet -> Text -> Text -> m a -> m a
traceIfPresent attrs key line action = do
  present <- attrSetMember key attrs
  if present then addErrorTrace line action else action

-- | A Boolean as upstream's @forceBool@ reads it, refused with its message
-- (eval.cc): a derivation's switches and the
-- @recursive@ of @builtins.path@.
expectBool :: (MonadEval m) => NixValue -> m Bool
expectBool (VBool b) = pure b
expectBool other = expectedFailure "a Boolean" other

-- | A thunk's value, which must be a Boolean ('expectBool').
forceBool :: (MonadEval m) => Thunk -> m Bool
forceBool = force >=> expectBool

-- | A thunk's value, which must be a string with no context
-- ('structuredStringValue'), and is never a value coerced to one.
forceStringNoCtx :: (MonadEval m) => Thunk -> m BS.ByteString
forceStringNoCtx = force >=> structuredStringValue RefuseContext

-- | The store path a value spells, the value given as the action that
-- forces it ('coerceToString'): coerced to a string as a string coerces
-- with neither the coercions that only some contexts allow nor the copy of
-- a path to the store, then read as the path of a store object, which a
-- string that is none is refused as.  A string that is not UTF-8 spells no
-- store path, and is refused as such.
coerceToStorePath :: (MonadEval m) => m NixValue -> m StorePath
coerceToStorePath forced = do
  (bytes, _) <- coerceToString CoerceBasic force applyCell coercePathVerbatim forced
  spelled <- decodedText "a store path" bytes
  maybe (throwEvalError ("path '" <> spelled <> "' is not in the Nix store")) pure (parseStorePath defaultStoreDir spelled)

-- ---------------------------------------------------------------------------
-- Builtin implementations - hashFile, readFileType
-- ---------------------------------------------------------------------------

-- | @builtins.hashFile algo path@ - hash raw bytes of a file on disk.
-- Returns base-16 hex string, matching @builtins.hashString@ output format.
-- The algorithm is read as upstream's @forceStringNoCtx@ reads it and
-- refused before the path is realised or read (@prim_hashFile@ in
-- primops.cc).
builtinHashFile :: (MonadEval m) => NixValue -> BuiltinArg -> m NixValue
builtinHashFile algoVal pathArg = do
  algoName <- decodedText "builtins.hashFile" =<< structuredStringValue RefuseContext algoVal
  digest <- refusing (hexDigestOf algoName)
  bytes <- readFileBytes =<< realisePath "builtins.hashFile" =<< argValue pathArg
  pure (mkStr (digest bytes))

-- | Raise a 'Refusal' as the evaluation's error, in the words the
-- experimental features the configuration enables give it: upstream's when
-- the feature it needs is off, and nova-nix's own when it is on.
throwReadRefusal :: (MonadEval m) => Refusal -> m a
throwReadRefusal refusal = do
  policy <- evalPolicy
  throwEvalError (refusalText (epExperimentalFeatures policy) refusal)

-- | The value of an answer, or its refusal raised ('throwReadRefusal').
refusing :: (MonadEval m) => Either Refusal a -> m a
refusing = either throwReadRefusal pure

-- | The base-16 digest an algorithm's name selects, or why none is
-- ('hashAlgoRefusal').
hexDigestOf :: Text -> Either Refusal (BS.ByteString -> Text)
hexDigestOf algo = case algo of
  "sha256" -> Right (\bytes -> digestToHex (CH.hash bytes :: CH.Digest CH.SHA256))
  "sha512" -> Right (\bytes -> digestToHex (CH.hash bytes :: CH.Digest CH.SHA512))
  "sha1" -> Right (\bytes -> digestToHex (CH.hash bytes :: CH.Digest CH.SHA1))
  "md5" -> Right (\bytes -> digestToHex (CH.hash bytes :: CH.Digest CH.MD5))
  _ -> Left (hashAlgoRefusal algo)

-- | @builtins.readFileType path@ - classify a filesystem entry.
-- Returns @"regular"@, @"directory"@, @"symlink"@, or @"unknown"@.
builtinReadFileType :: (MonadEval m) => NixValue -> m NixValue
builtinReadFileType val = mkStr <$> (getFileType =<< realisePath "builtins.readFileType" val)

-- ---------------------------------------------------------------------------
-- Builtin implementations - convertHash
-- ---------------------------------------------------------------------------

-- | @builtins.convertHash { hash, hashAlgo?, toHashFormat }@ - convert
-- between hash representations.  Supports base16, nix32, base64, and sri.
builtinConvertHash :: (MonadEval m) => NixValue -> m NixValue
builtinConvertHash (VAttrs attrs) = do
  hashVal <- requireStrAttr "convertHash" "hash" attrs
  -- hashAlgo, when given, is parsed before the hash and handed to
  -- Hash::parseAny (prim_convertHash in primops.cc), so an unknown one is
  -- refused, and a tag naming another algorithm too.
  hasAlgo <- attrSetMember "hashAlgo" attrs
  expected <-
    if hasAlgo
      then do
        algo <- requireStrAttr "convertHash" "hashAlgo" attrs
        Just algo <$ refusing (parseHashAlgo algo)
      else pure Nothing
  -- toHashFormat is parsed before the hash is decoded, so an unknown
  -- format is refused whatever the hash holds.
  toFmt <- requireStrAttr "convertHash" "toHashFormat" attrs
  render <- either throwEvalError pure (hashRenderer toFmt)
  -- The deprecated name is warned of as it is parsed, before the hash is
  -- decoded, as upstream's parseHashFormatOpt warns (hash.cc).
  when (toFmt == "base32") $
    warnMessage "\"base32\" is a deprecated alias for hash format \"nix32\"."
  (algo, rawBytes) <- refusing (parseAnyHash expected hashVal)
  pure (mkStr (render algo rawBytes))
builtinConvertHash other =
  expectedFailure "a set" other

-- | The rendering a @toHashFormat@ name selects, given a digest's
-- algorithm and bytes, or upstream's refusal of a name it does not know
-- (@parseHashFormat@ in hash.cc).  @base32@ is the deprecated name of
-- @nix32@.
hashRenderer :: Text -> Either Text (Text -> BS.ByteString -> Text)
hashRenderer = \case
  "base16" -> Right (const bytesToHexText)
  "nix32" -> Right (const Nix32.encode)
  "base32" -> Right (const Nix32.encode)
  "base64" -> Right (const bytesToBase64)
  "sri" -> Right (\algo digest -> algo <> "-" <> bytesToBase64 digest)
  other -> Left ("unknown hash format '" <> other <> "', expect 'base16', 'base32', 'base64', or 'sri'")

-- | Read a hash as upstream's @newHashAllowEmpty@ does (hash.cc): an empty
-- one is the digest of @expected@ whose every byte is zero, which upstream
-- warns of, naming it in SRI, and is refused with no @expected@; any other
-- is read as 'parseAnyHash' reads it.
newHashAllowEmpty :: (MonadEval m) => Maybe Text -> Text -> m (Text, BS.ByteString)
newHashAllowEmpty expected original
  | T.null original = case expected of
      Nothing -> throwEvalError "empty hash requires explicit hash algorithm"
      Just algo -> do
        size <- refusing (parseHashAlgo algo)
        let zero = BS.replicate size 0
        warnMessage ("found empty hash, assuming '" <> algo <> "-" <> bytesToBase64 zero <> "'")
        pure (algo, zero)
  | otherwise = refusing (parseAnyHash expected original)

-- | Require a string attribute from an attrset, read as upstream's
-- @forceStringNoCtx@ reads it ('structuredStringValue'): a string, never
-- a value coerced to one, and one with no context, under upstream's line
-- naming the attribute.  A missing one is refused as upstream's
-- @EvalState::getAttr@ refuses it ('missingAttr'), under its line.
requireStrAttr :: (MonadEval m) => Text -> Text -> AttrSet -> m Text
requireStrAttr ctx key attrs =
  attrSetLookup key attrs >>= \case
    Just thunk ->
      addErrorTrace ("while evaluating the attribute '" <> key <> "'") $
        force thunk >>= structuredStringValue RefuseContext >>= decodedText ("builtins." <> ctx)
    Nothing -> missingAttr ("while locating the attribute '" <> key <> "'") key

-- ---------------------------------------------------------------------------
-- Base64 encoding - delegates to nova-cache (base64-bytestring under the hood)
-- ---------------------------------------------------------------------------

-- | Encode bytes to base64.
bytesToBase64 :: BS.ByteString -> Text
bytesToBase64 = B64.encode

-- ---------------------------------------------------------------------------
-- Builtin implementations - fromTOML
-- ---------------------------------------------------------------------------

-- | @builtins.fromTOML str@ - parse a TOML document to a Nix value.
-- Hand-rolled parser covering the TOML v1.0 subset used by nixpkgs:
-- bare/quoted keys, dotted keys, basic/literal strings (multiline),
-- integers (dec/hex/oct/bin), floats (inc. inf/nan), booleans,
-- inline tables, arrays, array-of-tables, and standard tables.
-- A date or a time is refused once the whole document has parsed, as
-- upstream Nix refuses one unless its @parse-toml-timestamps@ experimental
-- feature, which nova-nix does not have, is on.
builtinFromTOML :: (MonadEval m) => NixValue -> m NixValue
builtinFromTOML (VStr s _) = do
  -- TOML is UTF-8 by definition; upstream's parser rejects invalid bytes.
  decoded <- decodedText "builtins.fromTOML" s
  case parseTOML decoded of
    Right toml -> tomlToNix toml
    Left err -> throwEvalError ("builtins.fromTOML: " <> err)
builtinFromTOML other = expectedFailure "a string" other

-- | Intermediate TOML value before conversion to NixValue.
data TOMLValue
  = TOMLStr !Text
  | TOMLInt !Int64
  | TOMLFloat !Double
  | TOMLBool !Bool
  | TOMLArray ![TOMLValue]
  | TOMLTable !(Map Text TOMLValue)
  | -- | A date, a time, or both, which no value holds.
    TOMLDatetime
  deriving (Show)

-- | Parse a TOML document: its top-level table.
parseTOML :: Text -> Either Text TOMLValue
parseTOML input = TOMLTable <$> parseTOMLDoc (T.lines input)

-- | Convert a TOMLValue to NixValue.
tomlToNix :: (MonadEval m) => TOMLValue -> m NixValue
tomlToNix val = case val of
  TOMLDatetime -> throwEvalError "while parsing TOML: Dates and times are not supported"
  TOMLStr s -> pure (mkStr s)
  TOMLInt n -> pure (VInt n)
  TOMLFloat d -> pure (VFloat d)
  TOMLBool b -> pure (VBool b)
  TOMLArray xs -> mapM tomlToNix xs >>= valuesList
  TOMLTable m -> traverse tomlToNix m >>= valuesSet SetFromTOML

-- | Parse all lines of a TOML document into a table.
parseTOMLDoc :: [Text] -> Either Text (Map Text TOMLValue)
parseTOMLDoc lns = go lns [] Map.empty
  where
    go [] _ root = Right root
    go (line : rest) currentPath root
      | T.null stripped || T.isPrefixOf "#" stripped =
          -- Empty line or comment
          go rest currentPath root
      | T.isPrefixOf "[[" stripped && T.isSuffixOf "]]" stripped =
          -- Array of tables: [[key]]
          let keyStr = T.strip (T.drop 2 (T.dropEnd 2 stripped))
              keys = parseDottedKey keyStr
           in go rest keys (insertArrayTable keys root)
      | T.isPrefixOf "[" stripped && T.isSuffixOf "]" stripped =
          -- Standard table: [key]
          let keyStr = T.strip (T.drop 1 (T.dropEnd 1 stripped))
              keys = parseDottedKey keyStr
           in go rest keys (ensureTable keys root)
      | otherwise =
          -- Key = value pair.  The value may span physical lines (arrays
          -- and multi-line strings - the Cargo.lock shapes), so join
          -- until brackets and multi-line string delimiters balance.
          let (logical, remaining) = joinLogicalLine stripped rest
           in case parseKVLine logical of
                Right (keys, val) ->
                  go remaining currentPath (insertNested (currentPath ++ keys) val root)
                Left err -> Left err
      where
        stripped = T.strip line

-- | Which TOML string form a scan position is inside.
data TomlStringState = TSNone | TSBasic | TSLiteral | TSMultiBasic | TSMultiLiteral
  deriving (Eq)

-- | Scanner state for joining physical lines into one logical
-- key = value line: array-bracket depth outside strings, plus the
-- string form currently open.
data TomlScan = TomlScan
  { tsBracketDepth :: !Int,
    tsString :: !TomlStringState
  }

emptyTomlScan :: TomlScan
emptyTomlScan = TomlScan 0 TSNone

-- | Whether a logical value is still open at end of line: inside a
-- multi-line string, or under an unclosed array bracket.  A single-line
-- string left open is NOT continuable (TOML basic\/literal strings
-- cannot span lines) - the value parser reports that case.
tomlNeedsMoreLines :: TomlScan -> Bool
tomlNeedsMoreLines st =
  tsBracketDepth st > 0
    || tsString st == TSMultiBasic
    || tsString st == TSMultiLiteral

-- | Scan one physical line, returning the state at end of line and the
-- line's visible text: a comment outside strings is cut here, where the
-- string context is still known (@#@ inside any string form is content).
scanTomlLine :: TomlScan -> Text -> (TomlScan, Text)
scanTomlLine st0 line = go st0 line 0
  where
    go st t !seen = case T.uncons t of
      Nothing -> (st, line)
      Just (c, rest) ->
        let one newSt = go newSt rest (seen + 1)
            jump n newSt = go newSt (T.drop (n - 1) rest) (seen + n)
         in case tsString st of
              TSBasic
                | c == '\\' -> jump 2 st
                | c == '"' -> one st {tsString = TSNone}
                | otherwise -> one st
              TSLiteral
                | c == '\'' -> one st {tsString = TSNone}
                | otherwise -> one st
              TSMultiBasic
                | c == '\\' -> jump 2 st
                | c == '"', Just _ <- T.stripPrefix "\"\"" rest -> jump 3 st {tsString = TSNone}
                | otherwise -> one st
              TSMultiLiteral
                | c == '\'', Just _ <- T.stripPrefix "''" rest -> jump 3 st {tsString = TSNone}
                | otherwise -> one st
              TSNone
                | c == '#' -> (st, T.take seen line)
                | c == '"', Just _ <- T.stripPrefix "\"\"" rest -> jump 3 st {tsString = TSMultiBasic}
                | c == '"' -> one st {tsString = TSBasic}
                | c == '\'', Just _ <- T.stripPrefix "''" rest -> jump 3 st {tsString = TSMultiLiteral}
                | c == '\'' -> one st {tsString = TSLiteral}
                | c == '[' -> one st {tsBracketDepth = tsBracketDepth st + 1}
                | c == ']' -> one st {tsBracketDepth = max 0 (tsBracketDepth st - 1)}
                | otherwise -> one st

-- | Join physical lines into one logical key = value line, returning it
-- with the unconsumed lines.  An unterminated construct at end of input
-- hands what accumulated to the value parser, which reports the specific
-- failure.
joinLogicalLine :: Text -> [Text] -> (Text, [Text])
joinLogicalLine firstLine rest0 =
  let (st0, visible0) = scanTomlLine emptyTomlScan firstLine
   in go st0 [visible0] rest0
  where
    -- Reversed line chunks, joined once - O(n) in the logical line's
    -- length instead of the O(n^2) of appending per physical line.
    go st !chunks remaining
      | not (tomlNeedsMoreLines st) = (T.intercalate "\n" (reverse chunks), remaining)
      | otherwise = case remaining of
          [] -> (T.intercalate "\n" (reverse chunks), [])
          (next : more) ->
            let (advanced, visible) = scanTomlLine st next
             in go advanced (visible : chunks) more

-- | Parse a key = value line.
parseKVLine :: Text -> Either Text ([Text], TOMLValue)
parseKVLine line =
  let (keyPart, afterEq) = splitAtEquals line
   in case T.uncons afterEq of
        Nothing -> Left ("expected '=' in: " <> line)
        Just _ -> do
          let val = T.strip afterEq
          parsed <- parseTOMLValue val
          Right (parseDottedKey (T.strip keyPart), parsed)

-- | Split a line at the first unquoted '=' sign.
-- O(n) via bulk spans into a chunk list instead of O(n^2) T.snoc.
splitAtEquals :: Text -> (Text, Text)
splitAtEquals = go []
  where
    keyPart chunks = T.concat (reverse chunks)
    go !chunks t = case T.uncons t of
      Nothing -> (keyPart chunks, T.empty)
      Just ('=', rest) -> (keyPart chunks, rest)
      Just ('"', rest) ->
        let (quoted, after) = T.break (== '"') rest
         in case T.uncons after of
              Just ('"', r) -> go ("\"" : quoted : "\"" : chunks) r
              _ -> go (quoted : "\"" : chunks) after
      Just ('\'', rest) ->
        let (quoted, after) = T.break (== '\'') rest
         in case T.uncons after of
              Just ('\'', r) -> go ("'" : quoted : "'" : chunks) r
              _ -> go (quoted : "'" : chunks) after
      Just (_, _) ->
        let (plain, after) = T.break (\c -> c == '=' || c == '"' || c == '\'') t
         in go (plain : chunks) after

-- | Parse dotted key like @foo.bar."baz qux"@ into @["foo", "bar", "baz qux"]@.
parseDottedKey :: Text -> [Text]
parseDottedKey t
  | T.null t = []
  | otherwise = case T.uncons t of
      Just ('"', rest) ->
        let (key, after) = T.break (== '"') rest
         in key : parseDottedKey (T.drop 1 (T.stripStart (dropDot after)))
      Just ('\'', rest) ->
        let (key, after) = T.break (== '\'') rest
         in key : parseDottedKey (T.drop 1 (T.stripStart (dropDot after)))
      _ ->
        let (key, after) = T.break (\c -> c == '.' || c == '"') t
         in T.strip key : case T.uncons after of
              Nothing -> []
              Just _ -> parseDottedKey (T.drop 1 (T.stripStart after))
  where
    dropDot txt = case T.uncons txt of
      Just ('.', rest) -> rest
      _ -> txt

-- | Parse a TOML value (right side of '=').
parseTOMLValue :: Text -> Either Text TOMLValue
parseTOMLValue t =
  let stripped = T.strip t
      -- Strip inline comments (not inside strings)
      cleaned = stripInlineComment stripped
   in case T.uncons cleaned of
        Nothing -> Left "empty value"
        Just ('"', _)
          | T.isPrefixOf "\"\"\"" cleaned -> parseMultilineBasicStr (T.drop 3 cleaned)
          | otherwise -> parseBasicStr (T.drop 1 cleaned)
        Just ('\'', _)
          | T.isPrefixOf "'''" cleaned -> parseMultilineLiteralStr (T.drop 3 cleaned)
          | otherwise -> parseLiteralStr (T.drop 1 cleaned)
        Just ('{', _) -> parseInlineTable cleaned
        Just ('[', _) -> parseInlineArray cleaned
        Just ('t', _)
          | T.isPrefixOf "true" cleaned -> Right (TOMLBool True)
        Just ('f', _)
          | T.isPrefixOf "false" cleaned -> Right (TOMLBool False)
        Just ('i', _)
          | T.isPrefixOf "inf" cleaned -> Right (TOMLFloat (1 / 0))
        Just ('+', rest)
          | T.isPrefixOf "inf" rest -> Right (TOMLFloat (1 / 0))
          | T.isPrefixOf "nan" rest -> Right (TOMLFloat (0 / 0))
        Just ('-', rest)
          | T.isPrefixOf "inf" rest -> Right (TOMLFloat (negate (1 / 0)))
          | T.isPrefixOf "nan" rest -> Right (TOMLFloat (0 / 0))
        Just ('n', _)
          | T.isPrefixOf "nan" cleaned -> Right (TOMLFloat (0 / 0))
        _ -> parseTOMLNumberOrDatetime cleaned

-- | Strip inline comment from a value (not inside quotes).
-- O(n) via bulk spans into a chunk list instead of O(n^2)
-- per-character T.cons (each cons copies the whole tail).
stripInlineComment :: Text -> Text
stripInlineComment = go (0 :: Int) []
  where
    finish chunks = T.concat (reverse chunks)
    go depth !chunks t = case T.uncons t of
      Nothing -> finish chunks
      Just ('#', _) | depth == 0 -> finish chunks
      Just ('"', rest)
        | depth == 0 ->
            let (str, after) = T.break (== '"') rest
             in go depth (T.take 1 after : str : "\"" : chunks) (T.drop 1 after)
      Just ('[', rest) -> go (depth + 1) ("[" : chunks) rest
      Just ('{', rest) -> go (depth + 1) ("{" : chunks) rest
      Just (']', rest) -> go (max 0 (depth - 1)) ("]" : chunks) rest
      Just ('}', rest) -> go (max 0 (depth - 1)) ("}" : chunks) rest
      Just (c, rest) ->
        -- c is plain (or a quote/hash inside brackets, kept as content);
        -- take it plus the whole plain run after it in one span.
        let (plain, after) = T.break scanBreak rest
         in go depth (plain : T.singleton c : chunks) after
    scanBreak c = c == '#' || c == '"' || c == '[' || c == '{' || c == ']' || c == '}'

-- | Parse a basic (double-quoted) TOML string.
-- O(n) via chunk list + T.concat instead of O(n^2) T.snoc.
parseBasicStr :: Text -> Either Text TOMLValue
parseBasicStr = go []
  where
    go !chunks t = case T.uncons t of
      Nothing -> Left "unterminated basic string"
      Just ('"', _) -> Right (TOMLStr (T.concat (reverse chunks)))
      Just ('\\', rest) -> case T.uncons rest of
        Just ('n', r) -> go ("\n" : chunks) r
        Just ('t', r) -> go ("\t" : chunks) r
        Just ('r', r) -> go ("\r" : chunks) r
        Just ('\\', r) -> go ("\\" : chunks) r
        Just ('"', r) -> go ("\"" : chunks) r
        Just ('b', r) -> go ("\b" : chunks) r
        Just ('f', r) -> go ("\f" : chunks) r
        Just ('u', r) -> case parseHex4 r of
          Just (cp, r2) -> go (T.singleton (chr cp) : chunks) r2
          Nothing -> Left "invalid \\u escape"
        _ -> Left "invalid escape sequence"
      Just (c, rest) -> go (T.singleton c : chunks) rest

-- | Parse a literal (single-quoted) TOML string.
parseLiteralStr :: Text -> Either Text TOMLValue
parseLiteralStr t =
  let (content, rest) = T.break (== '\'') t
   in case T.uncons rest of
        Just ('\'', _) -> Right (TOMLStr content)
        _ -> Left "unterminated literal string"

-- | Parse a multiline basic string.
parseMultilineBasicStr :: Text -> Either Text TOMLValue
parseMultilineBasicStr t =
  case T.breakOn "\"\"\"" t of
    (content, rest)
      | T.isPrefixOf "\"\"\"" rest ->
          Right (TOMLStr (T.replace "\\\n" "" (stripLeadingNewline content)))
      | otherwise -> Left ("unterminated multiline basic string, remaining: " <> T.take 20 rest)

-- | Parse a multiline literal string.
parseMultilineLiteralStr :: Text -> Either Text TOMLValue
parseMultilineLiteralStr t =
  case T.breakOn "'''" t of
    (content, rest)
      | T.isPrefixOf "'''" rest -> Right (TOMLStr (stripLeadingNewline content))
      | otherwise -> Left "unterminated multiline literal string"

-- | Strip a leading newline (TOML spec: first newline after opening quotes is trimmed).
stripLeadingNewline :: Text -> Text
stripLeadingNewline t = case T.uncons t of
  Just ('\n', rest) -> rest
  Just ('\r', rest) -> case T.uncons rest of
    Just ('\n', r) -> r
    _ -> rest
  _ -> t

-- | Parse a TOML number or datetime.
parseTOMLNumberOrDatetime :: Text -> Either Text TOMLValue
parseTOMLNumberOrDatetime s
  -- Hex, octal, binary integers
  | T.isPrefixOf "0x" s || T.isPrefixOf "0X" s = parseHexInt (T.drop 2 s)
  | T.isPrefixOf "0o" s || T.isPrefixOf "0O" s = parseOctInt (T.drop 2 s)
  | T.isPrefixOf "0b" s || T.isPrefixOf "0B" s = parseBinInt (T.drop 2 s)
  -- Contains date or time separators, so a date or a time
  | T.any (== 'T') s && T.any (== '-') s = Right TOMLDatetime
  | T.count "-" s >= 2 && T.any isDigit s = Right TOMLDatetime
  | T.any (== ':') s && T.any isDigit s = Right TOMLDatetime
  -- Float (has dot or exponent)
  | T.any (== '.') s || T.any (\c -> c == 'e' || c == 'E') s = parseFloat s
  -- Plain integer
  | otherwise = parseInt s

-- | Parse a plain decimal integer, ignoring underscores.
parseInt :: Text -> Either Text TOMLValue
parseInt t =
  let cleaned = T.filter (/= '_') t
      (sign, digits) = case T.uncons cleaned of
        Just ('+', rest) -> (1 :: Integer, rest)
        Just ('-', rest) -> (-1, rest)
        _ -> (1, cleaned)
   in case readDecimal digits of
        Just n -> tomlInt t (sign * n)
        Nothing -> Left ("invalid integer: " <> t)

parseHexInt :: Text -> Either Text TOMLValue
parseHexInt t =
  let cleaned = T.filter (/= '_') t
   in case readHexT cleaned of
        Just n -> tomlInt t n
        Nothing -> Left ("invalid hex integer: " <> t)

parseOctInt :: Text -> Either Text TOMLValue
parseOctInt t =
  let cleaned = T.filter (/= '_') t
   in case readOctT cleaned of
        Just n -> tomlInt t n
        Nothing -> Left ("invalid octal integer: " <> t)

parseBinInt :: Text -> Either Text TOMLValue
parseBinInt t =
  let cleaned = T.filter (/= '_') t
   in case readBinT cleaned of
        Just n -> tomlInt t n
        Nothing -> Left ("invalid binary integer: " <> t)

-- | Finish a parsed TOML integer: a value outside the 64-bit signed range
-- is a parse error, as upstream's TOML parser reports - silently wrapping
-- would hand the evaluator a different number than the document wrote.
tomlInt :: Text -> Integer -> Either Text TOMLValue
tomlInt original n
  | n < toInteger (minBound :: Int64) || n > toInteger (maxBound :: Int64) =
      Left ("integer out of 64-bit range: " <> original)
  | otherwise = Right (TOMLInt (fromInteger n))

parseFloat :: Text -> Either Text TOMLValue
parseFloat t =
  let cleaned = T.filter (/= '_') t
   in case readDouble cleaned of
        Just d -> Right (TOMLFloat d)
        Nothing -> Left ("invalid float: " <> t)

-- Digit readers accumulate an unbounded 'Integer'; 'tomlInt' applies the
-- 64-bit range gate after any sign, so the minimum int64 (whose magnitude
-- alone exceeds the maximum) still parses.

-- | Read an unbounded decimal integer from Text.
readDecimal :: Text -> Maybe Integer
readDecimal t
  | T.null t = Nothing
  | T.all isDigit t = Just (T.foldl' (\acc c -> acc * 10 + fromIntegral (digitToInt c)) 0 t)
  | otherwise = Nothing

readHexT :: Text -> Maybe Integer
readHexT t
  | T.null t = Nothing
  | T.all isHexDigit t = Just (T.foldl' (\acc c -> acc * 16 + fromIntegral (digitToInt c)) 0 t)
  | otherwise = Nothing

readOctT :: Text -> Maybe Integer
readOctT t
  | T.null t = Nothing
  | T.all isOctDigit t =
      Just (T.foldl' (\acc c -> acc * 8 + fromIntegral (digitToInt c)) 0 t)
  | otherwise = Nothing

readBinT :: Text -> Maybe Integer
readBinT t
  | T.null t = Nothing
  | T.all (\c -> c == '0' || c == '1') t =
      Just (T.foldl' (\acc c -> acc * 2 + fromIntegral (digitToInt c)) 0 t)
  | otherwise = Nothing

readDouble :: Text -> Maybe Double
readDouble t = case reads (T.unpack t) of
  [(d, "")] -> Just d
  _ -> Nothing

-- | Parse an inline table: @{ key = val, ... }@.
parseInlineTable :: Text -> Either Text TOMLValue
parseInlineTable t = case T.uncons t of
  Just ('{', rest) ->
    let inner = T.strip (T.dropWhileEnd (== '}') (T.strip rest))
     in if T.null inner
          then Right (TOMLTable Map.empty)
          else do
            pairs <- mapM parseInlineKV (splitCommas inner)
            Right (TOMLTable (Map.fromList (concatMap flattenPair pairs)))
  _ -> Left "expected '{'"
  where
    flattenPair (keys, val) = case keys of
      [] -> []
      [k] -> [(k, val)]
      (k : ks) -> [(k, nestKeys ks val)]
    nestKeys [] v = v
    nestKeys (k : ks) v = TOMLTable (Map.singleton k (nestKeys ks v))

-- | Parse an inline array: @[ val, ... ]@.
parseInlineArray :: Text -> Either Text TOMLValue
parseInlineArray t = case T.uncons t of
  Just ('[', rest) ->
    let inner = T.strip (T.dropWhileEnd (== ']') (T.strip rest))
     in if T.null inner
          then Right (TOMLArray [])
          else do
            vals <- mapM (parseTOMLValue . T.strip) (splitCommas inner)
            Right (TOMLArray vals)
  _ -> Left "expected '['"

-- | Parse a single key=value pair in an inline table.
parseInlineKV :: Text -> Either Text ([Text], TOMLValue)
parseInlineKV t =
  let (keyPart, afterEq) = splitAtEquals (T.strip t)
   in do
        val <- parseTOMLValue (T.strip afterEq)
        Right (parseDottedKey (T.strip keyPart), val)

-- | Split on commas not inside brackets or braces.
-- O(n) via chunk list + T.concat instead of O(n^2) T.snoc.
splitCommas :: Text -> [Text]
splitCommas = go (0 :: Int) []
  where
    finalize chunks =
      let t = T.concat (reverse chunks)
       in [t | not (T.null (T.strip t))]
    go _ !chunks t | T.null t = finalize chunks
    go depth !chunks t = case T.uncons t of
      Nothing -> finalize chunks
      Just (',', rest) | depth == 0 -> T.concat (reverse chunks) : go 0 [] rest
      Just ('[', rest) -> go (depth + 1) ("[" : chunks) rest
      Just ('{', rest) -> go (depth + 1) ("{" : chunks) rest
      Just (']', rest) -> go (max 0 (depth - 1)) ("]" : chunks) rest
      Just ('}', rest) -> go (max 0 (depth - 1)) ("}" : chunks) rest
      Just ('"', rest) ->
        let (str, after) = T.break (== '"') rest
            consumed = "\"" <> str <> T.take 1 after
         in go depth (consumed : chunks) (T.drop 1 after)
      Just (c, rest) -> go depth (T.singleton c : chunks) rest

-- | Insert a value at a nested key path into a table.
insertNested :: [Text] -> TOMLValue -> Map Text TOMLValue -> Map Text TOMLValue
insertNested [] _ m = m
insertNested [k] v m = Map.insert k v m
insertNested (k : ks) v m = case Map.lookup k m of
  -- Under a [[table]] header the path crosses an array of tables: keys
  -- belong to its LAST element, not to a table replacing the array.
  Just (TOMLArray xs)
    | (TOMLTable lastInner : prev) <- reverse xs ->
        Map.insert k (TOMLArray (reverse prev ++ [TOMLTable (insertNested ks v lastInner)])) m
  Just (TOMLTable inner) -> Map.insert k (TOMLTable (insertNested ks v inner)) m
  _ -> Map.insert k (TOMLTable (insertNested ks v Map.empty)) m

-- | Ensure a table path exists (for @[table]@ headers).
ensureTable :: [Text] -> Map Text TOMLValue -> Map Text TOMLValue
ensureTable [] m = m
ensureTable [k] m = case Map.lookup k m of
  Just (TOMLTable _) -> m
  Nothing -> Map.insert k (TOMLTable Map.empty) m
  _ -> m
ensureTable (k : ks) m =
  let sub = case Map.lookup k m of
        Just (TOMLTable inner) -> inner
        _ -> Map.empty
   in Map.insert k (TOMLTable (ensureTable ks sub)) m

-- | Insert an entry into an array-of-tables (@[[table]]@).
insertArrayTable :: [Text] -> Map Text TOMLValue -> Map Text TOMLValue
insertArrayTable [] m = m
insertArrayTable [k] m = case Map.lookup k m of
  Just (TOMLArray xs) -> Map.insert k (TOMLArray (xs ++ [TOMLTable Map.empty])) m
  Nothing -> Map.insert k (TOMLArray [TOMLTable Map.empty]) m
  _ -> Map.insert k (TOMLArray [TOMLTable Map.empty]) m
insertArrayTable (k : ks) m =
  let sub = case Map.lookup k m of
        Just (TOMLTable inner) -> inner
        Just (TOMLArray xs) ->
          -- Descend into the last element of the array
          case reverse xs of
            (TOMLTable inner : _) -> inner
            _ -> Map.empty
        _ -> Map.empty
      updated = insertArrayTable ks sub
   in case Map.lookup k m of
        Just (TOMLArray xs) ->
          case reverse xs of
            (TOMLTable _ : prev) ->
              Map.insert k (TOMLArray (reverse prev ++ [TOMLTable updated])) m
            _ -> Map.insert k (TOMLTable updated) m
        _ -> Map.insert k (TOMLTable updated) m

-- ---------------------------------------------------------------------------
-- Builtin implementations - toXML
-- ---------------------------------------------------------------------------

-- | @builtins.toXML val@ - the value as upstream's @prim_toXML@ writes it:
-- @printValueAsXML@ forcing every value and recording no positions
-- (value-to-xml.cc and xml-writer.cc at 2.24.9).  The result keeps the
-- contexts of the strings written into it, so a derivation built from the
-- document depends on the store paths it names, as upstream's does.
--
-- Built over BYTES: upstream's writer copies a string into an attribute
-- value with only its five escapes, so invalid UTF-8 passes through raw
-- rather than erroring (unlike toJSON, whose upstream serializer
-- validates).
builtinToXML :: (MonadEval m) => BuiltinArg -> m NixValue
builtinToXML arg = do
  XmlWalk document (XmlWritten ctx _) _ <- xmlDocument (XmlMode ForceValues XmlWithoutLocations XmlRaises) (Just <$> argValue arg)
  pure (VStr (xmlBytes document) ctx)

-- | What @nix-instantiate --eval --xml@ writes for a result: the document
-- @builtins.toXML@ writes, with the positions of its attributes and
-- functions unless asked to leave them out.  A result is evaluated to its
-- first constructor, so what the writer reaches beyond it is forced under
-- 'ForceValues' (@--strict@), and otherwise is written as unevaluated
-- where evaluation has not forced it.  When evaluating what it writes
-- fails, the document is what was written up to the failure, with each
-- element that was open closed, and the failure still stands ('XmlStopped').
-- That holds for the failures of evaluation: a throw, an eval error and an
-- abort.  Any other exception raised while a part is forced, an
-- 'Control.Exception.IOException' or a 'Nix.Eval.CStatus.CStatusError',
-- propagates with no partial document written, where upstream closes its
-- elements as any exception unwinds through them; the command still exits
-- with status 1, as upstream's does.
resultAsXml :: (MonadEval m) => Forcing -> XmlLocations -> NixValue -> m (XmlOutput m)
resultAsXml forcing locations result = do
  XmlWalk document _ stopped <- xmlDocument (XmlMode forcing locations XmlStops) (pure (Just result))
  let bytes = xmlBytes document
  pure (maybe (XmlComplete bytes) (XmlStopped bytes) stopped)

-- | What a writer of a result as XML made.
data XmlOutput m
  = -- | The document.
    XmlComplete !BS.ByteString
  | -- | The document up to a failure that stopped the writer, its open
    -- elements closed, and the action that raises the failure again,
    -- which never returns, as its 'Void' result says.
    XmlStopped !BS.ByteString !(m Void)

-- | What a writer of XML does beyond the value: whether it forces what it
-- reaches, whether it gives positions, and what a failure does to it.
data XmlMode = XmlMode
  { xmlForcing :: !Forcing,
    xmlLocations :: !XmlLocations,
    xmlFailure :: !XmlFailure
  }

-- | What a failure to evaluate what a writer of XML reaches does.
data XmlFailure
  = -- | It escapes the writer, which makes no document: @builtins.toXML@.
    XmlRaises
  | -- | It ends the walk where it stands, and what was written stays:
    -- the elements open round it are closed, as @nix-instantiate@'s are
    -- as its error unwinds.
    XmlStops

-- | The document for a value given as the action that gives it, forced
-- or, for 'Nothing', a thunk, and the contexts of the strings in it.
xmlDocument :: (MonadEval m) => XmlMode -> m (Maybe NixValue) -> m (XmlWalk m)
xmlDocument mode root = do
  XmlWalk body written stopped <- valueToXML mode 1 (XmlWritten emptyContext Set.empty) root
  let document =
        "<?xml version='1.0' encoding='utf-8'?>\n"
          <> xmlOpen 0 "expr" []
          <> body
          <> xmlClose 0 "expr"
  pure (XmlWalk document written stopped)

-- | A builder's bytes.
xmlBytes :: BB.Builder -> BS.ByteString
xmlBytes = BL.toStrict . BB.toLazyByteString

-- | What a walk over part of a document wrote: its bytes, what the
-- document has gathered after it, and, for a walk a failure stopped, the
-- action that raises the failure again, which never returns.
data XmlWalk m = XmlWalk !BB.Builder !XmlWritten !(Maybe (m Void))

-- | What writing a document has gathered so far: the contexts of the
-- strings written, and the drvPaths of the derivations written in full,
-- each of which a later occurrence writes as @\<repeated /\>@ (upstream's
-- @drvsSeen@).  That is also what ends the cycle every derivation's
-- @all@ and output attributes close.
data XmlWritten = XmlWritten !StringContext !(Set.Set BS.ByteString)

-- | One XML attribute: its name and its unescaped value.
type XmlAttr = (BS.ByteString, BS.ByteString)

-- | Write one value as the element upstream writes for it, at the given
-- depth (an element's depth is the number of elements open around it, and
-- each level indents two spaces).  The value comes as the action that
-- gives it, forced as the mode says, which runs inside the call frame
-- taken for it, as upstream adds a level of call depth at every level it
-- writes and then forces the value when it is to, so a set that holds
-- itself, @builtins@ among them, fails as too deep.  A value never forced,
-- which only 'ReadForced' leaves, is written as @\<unevaluated /\>@.  A
-- failure of any of that ends the walk as the mode says ('XmlFailure'),
-- with nothing of this value written, as upstream opens the element of a
-- value only once it has forced it.
valueToXML :: (MonadEval m) => XmlMode -> Int -> XmlWritten -> m (Maybe NixValue) -> m (XmlWalk m)
valueToXML mode depth written forced =
  stopAtFailure mode written . withCallFrame $
    forced >>= \case
      Nothing -> leaf "unevaluated" []
      Just (VInt n) -> leaf "int" [("value", BC.pack (show n))]
      Just (VBool b) -> leaf "bool" [("value", if b then "true" else "false")]
      Just (VStr s ctx) ->
        let XmlWritten seenCtx seenDrvs = written
         in pure (XmlWalk (xmlEmpty depth "string" [("value", s)]) (XmlWritten (seenCtx <> ctx) seenDrvs) Nothing)
      Just (VPath p) -> leaf "path" [("value", TE.encodeUtf8 p)]
      Just VNull -> leaf "null" []
      Just (VFloat d) -> leaf "float" [("value", TE.encodeUtf8 (formatXmlFloat d))]
      Just (VList cl) ->
        xmlElement depth "list" [] $
          listThunks cl >>= writeChildren (\thunk inner -> valueToXML mode (depth + 1) inner (reachCell (xmlForcing mode) thunk)) written
      Just (VAttrs attrs) -> do
        identity <- xmlDerivationIdentity (xmlForcing mode) attrs
        case identity of
          Nothing -> xmlElement depth "attrs" [] (attrsToXML mode (depth + 1) written attrs)
          Just (drvAttrs, drvPath) ->
            let XmlWritten seenCtx seenDrvs = written
             in xmlElement depth "derivation" drvAttrs $
                  if BS.null drvPath || Set.member drvPath seenDrvs
                    then leafAt (depth + 1) "repeated" []
                    else attrsToXML mode (depth + 1) (XmlWritten seenCtx (Set.insert drvPath seenDrvs)) attrs
      Just (VLambda _ formals code) -> do
        located <- case xmlLocations mode of
          XmlWithLocations -> lambdaCodePos code >>= xmlPosition
          XmlWithoutLocations -> pure []
        xmlElement depth "function" (sortOn fst located) (pure (XmlWalk (formalsToXML (depth + 1) formals) written Nothing))
      -- A primop, applied in part or not at all, is not a lambda, which
      -- upstream writes as unevaluated (its FIXME: primops are not serialized).
      Just (VBuiltin _ _) -> leaf "unevaluated" []
  where
    leaf = leafAt depth
    leafAt at name attrs = pure (XmlWalk (xmlEmpty at name attrs) written Nothing)

-- | A step of the walk, which a failure ends where it stands when the mode
-- stops at one: the step has written nothing, and what the document has
-- gathered before it stays.  The failure is caught at the innermost value
-- and raised again at the top, once the document is written, so a line of
-- context added around a level of the walk between the two does not reach
-- it.
stopAtFailure :: (MonadEval m) => XmlMode -> XmlWritten -> m (XmlWalk m) -> m (XmlWalk m)
stopAtFailure mode written = case xmlFailure mode of
  XmlRaises -> id
  XmlStops -> handleEvalFailure (pure . XmlWalk mempty written . Just)

-- | Each attribute of a set, in name order, as an @attr@ element holding
-- its value, and its position when the mode gives them and it has one.
attrsToXML :: (MonadEval m) => XmlMode -> Int -> XmlWritten -> AttrSet -> m (XmlWalk m)
attrsToXML mode depth written attrs =
  attrSetToAscEntries attrs >>= writeChildren attrToXML written
  where
    attrToXML (name, entry) inner = do
      located <- case xmlLocations mode of
        XmlWithLocations | entryPos entry /= noPos -> xmlPosition (entryPos entry)
        _ -> pure []
      xmlElement depth "attr" (sortOn fst (("name", TE.encodeUtf8 name) : located)) $
        valueToXML mode (depth + 1) inner (reachCell (xmlForcing mode) (entryThunk entry))

-- | The attributes of an element that has a position: the file as @path@
-- when the position is in one, then @line@ and @column@, and for no
-- position a line and a column of 0, as upstream writes them.
xmlPosition :: (MonadCData m) => PosIdx -> m [XmlAttr]
xmlPosition pos =
  lookupPos pos >>= \case
    Just (PosInFile path line column) -> pure (("path", TE.encodeUtf8 path) : lineAndColumn line column)
    Just (PosInText line column) -> pure (lineAndColumn line column)
    Just (PosInStdin line column) -> pure (lineAndColumn line column)
    Nothing -> pure (lineAndColumn 0 0)
  where
    lineAndColumn :: Int -> Int -> [XmlAttr]
    lineAndColumn line column = [("line", BC.pack (show line)), ("column", BC.pack (show column))]

-- | Write each child in turn, threading what the document has gathered from
-- one to the next.  The first child whose walk a failure stopped ends the
-- walk of them all: what it wrote stays, and the children after it are not
-- written.
writeChildren :: (Monad m) => (a -> XmlWritten -> m (XmlWalk m)) -> XmlWritten -> [a] -> m (XmlWalk m)
writeChildren write = go mempty
  where
    go before written [] = pure (XmlWalk before written Nothing)
    go before written (child : rest) = do
      XmlWalk out next stopped <- write child written
      case stopped of
        Nothing -> go (before <> out) next rest
        Just _ -> pure (XmlWalk (before <> out) next stopped)

-- | The XML attributes of a derivation's element and the drvPath that
-- identifies it, or 'Nothing' for a set that is not a derivation: upstream's
-- @isDerivation@, a @type@ attribute that is the string @"derivation"@,
-- which it forces.  @drvPath@ and @outPath@ are written only when they are
-- strings, forced when the writer forces what it reaches and otherwise
-- when evaluation forced them already, and their contexts are not gathered
-- here: a derivation written in full gathers them as attributes, and a
-- repeated one adds none.
xmlDerivationIdentity :: (MonadEval m) => Forcing -> AttrSet -> m (Maybe ([XmlAttr], BS.ByteString))
xmlDerivationIdentity forcing attrs = do
  typeVal <- attrSetLookup "type" attrs >>= traverse force
  case typeVal of
    Just (VStr "derivation" _) -> do
      drvPath <- stringAttr "drvPath"
      outPath <- stringAttr "outPath"
      let present = [(key, s) | (key, Just s) <- [("drvPath", drvPath), ("outPath", outPath)]]
      pure (Just (present, fromMaybe "" drvPath))
    _ -> pure Nothing
  where
    stringAttr key = do
      found <- attrSetLookup key attrs >>= maybe (pure Nothing) (reachCell forcing)
      pure $ case found of
        Just (VStr s _) -> Just s
        _ -> Nothing

-- | A lambda's argument pattern: @varpat@ for a plain argument, otherwise
-- @attrspat@ naming the formals in name order, with the @\@@ binding and
-- the ellipsis as its attributes.
formalsToXML :: Int -> EvalFormals -> BB.Builder
formalsToXML depth formals = case formals of
  EFName name -> xmlEmpty depth "varpat" [("name", symbolBytes name)]
  EFSet entries ellipsis -> attrsPattern (ellipsisAttr ellipsis) entries
  EFNamedSet name entries ellipsis -> attrsPattern (ellipsisAttr ellipsis <> [("name", symbolBytes name)]) entries
  where
    symbolBytes = TE.encodeUtf8 . symbolText
    ellipsisAttr ellipsis = [("ellipsis", "1") | ellipsis]
    attrsPattern attrs entries =
      xmlOpen depth "attrspat" attrs
        <> foldMap (\name -> xmlEmpty (depth + 1) "attr" [("name", name)]) (sort (map (symbolBytes . efName) entries))
        <> xmlClose depth "attrspat"

-- | An element with children: the opening tag, what the children write one
-- level deeper, and the closing tag, which a failure that stopped the
-- children does not keep from being written.
xmlElement :: (Monad m) => Int -> BS.ByteString -> [XmlAttr] -> m (XmlWalk m) -> m (XmlWalk m)
xmlElement depth name attrs children = do
  XmlWalk inner written stopped <- children
  pure (XmlWalk (xmlOpen depth name attrs <> inner <> xmlClose depth name) written stopped)

-- | Upstream's @XMLWriter@ lines.  The attributes are written in the order
-- given, which callers keep sorted by name as upstream's @std::map@ is.
xmlOpen, xmlEmpty :: Int -> BS.ByteString -> [XmlAttr] -> BB.Builder
xmlOpen depth name attrs = xmlIndent depth <> "<" <> BB.byteString name <> foldMap xmlAttr attrs <> ">\n"
xmlEmpty depth name attrs = xmlIndent depth <> "<" <> BB.byteString name <> foldMap xmlAttr attrs <> " />\n"

xmlClose :: Int -> BS.ByteString -> BB.Builder
xmlClose depth name = xmlIndent depth <> "</" <> BB.byteString name <> ">\n"

xmlIndent :: Int -> BB.Builder
xmlIndent depth = BB.byteString (BC.replicate (2 * depth) ' ')

-- | One attribute with upstream's escapes.  A newline is written as a
-- character reference because an XML parser normalizes a literal one in an
-- attribute value to a space (XML 1.0, section 3.3.3).
xmlAttr :: XmlAttr -> BB.Builder
xmlAttr (name, value) = " " <> BB.byteString name <> "=\"" <> BC.foldr (\c rest -> escapeChar c <> rest) mempty value <> "\""
  where
    escapeChar '"' = "&quot;"
    escapeChar '<' = "&lt;"
    escapeChar '>' = "&gt;"
    escapeChar '&' = "&amp;"
    escapeChar '\n' = "&#xA;"
    escapeChar c = BB.char8 c

-- ---------------------------------------------------------------------------
-- Builtin implementations - builtins.path
-- ---------------------------------------------------------------------------

-- | @builtins.path { path; name?; filter?; sha256?; recursive?; }@
--
-- Copy a path to the store and return the store path as a string with
-- context.  @name@ defaults to the basename of @path@.  @recursive@,
-- true unless given, copies the tree at the path as a NAR, and false the
-- one file at it by its bytes ('flatFileCopy').  @filter@, when given,
-- decides which entries of a tree are copied ('filteredSourceNar').
builtinPath :: (MonadEval m) => NixValue -> m NixValue
builtinPath (VAttrs attrs) = do
  -- prim_path reads the arguments one at a time in the set's own order,
  -- refusing one it does not take at its turn, and checks for the path
  -- once that loop is done (primops.cc).  The order is by interned symbol,
  -- as upstream's attribute sets are sorted.  The path's context is
  -- realised only after that, in addPath.
  args <- attrSetFoldM readPathArgument noPathArguments attrs
  (pathStr, pathContext) <- maybe (throwEvalError "missing required 'path' attribute in the first argument to 'builtins.path'") pure (paPath args)
  -- An empty name is the path's base name, as prim_path's is.
  let name = fromMaybe (canonBaseName pathStr) (mfilter (not . T.null) (paName args))
      expectedDigest = paPin args
      -- Upstream compares the copy's store path with the one the pin
      -- gives (addPath in primops.cc); under one name and one method the two
      -- differ exactly when the digests do.
      mismatch = "store path mismatch in (possibly filtered) path added from '" <> pathStr <> "'"
  addingPath pathStr pathContext $ \refs -> do
    -- A pinned copy's path follows from the pin and the references.
    -- Upstream's addPath builds it once the context is realised and
    -- before it reads the tree (primops.cc), so a name it refuses is
    -- refused under the pinned hash, before the filter is applied, and
    -- when the store holds that path it is the result, the source never
    -- read and the filter never called.
    held <- heldPinnedPath name (paMethod args) refs expectedDigest
    storePathText <- case (held, paMethod args, paFilter args) of
      (Just pinned, _, _) -> pure pinned
      (Nothing, FlatIngestion, _) -> flatFileCopy pathStr name refs expectedDigest mismatch
      (Nothing, NarIngestion, Nothing) -> copyPathToStore Computed pathStr name refs (fmap (,const mismatch) expectedDigest)
      (Nothing, NarIngestion, Just keep) -> do
        narBytes <- filteredSourceNar keep pathStr
        -- The sha256 pin applies to the FILTERED tree, as upstream.
        addSourceNar name refs (fmap (,const mismatch) expectedDigest) narBytes
    pure (storePathString storePathText)
builtinPath other = expectedFailure "a set" other

-- | What @builtins.path@ has read of its arguments, as @prim_path@'s
-- locals hold them (primops.cc): a NAR copy until
-- @recursive@ says otherwise.
data PathArguments = PathArguments
  { paPath :: !(Maybe (Text, StringContext)),
    paName :: !(Maybe Text),
    paFilter :: !(Maybe NixValue),
    paMethod :: !FileIngestionMethod,
    paPin :: !(Maybe BS.ByteString)
  }

-- | The arguments before any is read.
noPathArguments :: PathArguments
noPathArguments = PathArguments Nothing Nothing Nothing NarIngestion Nothing

-- | One argument of @builtins.path@, read as @prim_path@ reads the one at
-- its key (primops.cc): @name@ and @sha256@ as strings with no context,
-- @filter@ as a function, each refused otherwise under upstream's line of
-- context for it, @recursive@ as a Boolean choosing a NAR or a flat copy,
-- and any key it does not take refused with its message.
readPathArgument :: (MonadEval m) => PathArguments -> Symbol -> AttrEntry -> m PathArguments
readPathArgument args name entry = case key of
  "path" -> (\path -> args {paPath = Just path}) <$> (coerceToPathWithContext "builtins.path" =<< force thunk)
  "name" -> (\named -> args {paName = Just named}) <$> (checked "`name` attribute" nameOf =<< force thunk)
  "filter" -> (\keep -> args {paFilter = Just keep}) <$> (checked "`filter` parameter" expectFunction =<< force thunk)
  "recursive" -> (\recursive -> args {paMethod = if recursive then NarIngestion else FlatIngestion}) <$> (expectBool =<< force thunk)
  "sha256" -> (\pin -> args {paPin = Just pin}) <$> (pathPin =<< force thunk)
  _ -> throwEvalError ("unsupported argument '" <> key <> "' to 'builtins.path'")
  where
    key = symbolText name
    thunk = entryThunk entry
    checked what check value = addErrorTrace ("while evaluating the " <> what <> " passed to builtins.path") (check value)
    nameOf value = decodedText "builtins.path" =<< structuredStringValue RefuseContext value
    pathPin pinVal = decodeSha256Pin =<< decodedText "builtins.path" =<< checked "`sha256` attribute" (structuredStringValue RefuseContext) pinVal

-- | The copy @recursive = false@ makes: the bytes of the file at the
-- path, its symlinks resolved, at their flat fixed-output path.
-- Upstream's addPath hands fetchToStore the resolved path
-- (primops.cc), and a flat dump reads the file and calls no filter
-- (@dumpPath@ in file-content-address.cc), which refuses what is no
-- regular file, a directory among them, as 'readFileBytes' does
-- (@PosixDirectorySourceAccessor::readFile@ in posix-source-accessor.cc
-- at 2.36.0).  A flat copy cannot have references, so one of a store
-- path that has some is refused once the file is read, as upstream's
-- addToStore refuses to make its path ('fixedOutputReferences').
flatFileCopy :: (MonadEval m) => Text -> Text -> Set.Set StorePath -> Maybe BS.ByteString -> Text -> m Text
flatFileCopy rawPath name refs pin mismatch = do
  bytes <- readFileBytes =<< resolveSymlinks rawPath
  case pin of
    Just expected | expected /= sha256Digest bytes -> throwEvalError mismatch
    _ -> pure ()
  either throwEvalError pure (fixedOutputReferences name "sha256" FlatIngestion refs)
  addFixedOutputFile Computed name bytes

-- | A store path as upstream's @mkStorePathString@ gives it (eval.cc): its
-- text, carrying itself as context.  What the source importers and the
-- fetchers return, so a coercion names the store path rather than copying
-- it again as it would a path value.
storePathString :: Text -> NixValue
storePathString storePathText =
  case parseStorePath defaultStoreDir storePathText of
    Just sp -> VStr (TE.encodeUtf8 storePathText) (plainContext sp)
    Nothing -> VStr (TE.encodeUtf8 storePathText) emptyContext

-- | Serialise a source tree to a NAR, keeping only entries the Nix filter
-- function accepts - upstream's addToStore filtering: the filter receives
-- @(path, type)@ for every entry BELOW the root (the root itself is never
-- filtered), and rejecting a directory prunes its whole subtree.  Child
-- paths hand the filter @parent/name@ with a forward slash; both path
-- styles reach Nix code only through separator-agnostic helpers like
-- @baseNameOf@.  A directory's entries are judged in the byte order of
-- their names, and a kept directory is walked before the entry after it,
-- as upstream's dump walks a tree (@dumpPath@ in archive.cc), so the
-- filter is called in upstream's order whatever order the directory
-- lists its entries in, and of two entries that would fail, the one
-- upstream reaches first is the one that does.
filteredSourceNar :: (MonadEval m) => NixValue -> Text -> m BS.ByteString
filteredSourceNar filterFn rawRoot = do
  -- The root is resolved through its symlinks before the walk, as
  -- upstream's addPath and filterSource resolve theirs: a root that is a
  -- symlink stores what it points at, and no entry below has a symlink
  -- above it for the lstats to refuse.
  rootPath <- resolveSymlinks rawRoot
  rootType <- getFileType rootPath
  entry <- buildEntry 0 rootPath rootType
  pure (NAR.serialise entry)
  where
    -- An entry 'narMaxDepth' levels below the root is refused once the
    -- filter has kept it, before it is read, as upstream's dump of a
    -- filtered tree refuses it: no parser accepts its archive.
    buildEntry depth path fileType
      | depth >= narMaxDepth =
          throwEvalError ("path '" <> path <> "' exceeds maximum NAR directory depth of " <> T.pack (show narMaxDepth))
      | otherwise = case fileType of
          "regular" -> do
            executable <- isExecutableFile path
            bytes <- readFileBytes path
            pure (NAR.NarRegular executable bytes)
          -- The store serialises the tree placed from this NAR back from
          -- disk to check it against the NAR, so a target is spelled as
          -- that serialisation spells one.
          "symlink" -> NAR.NarSymlink . narLinkTarget hostNarTargets <$> readSymlinkTarget path
          "directory" -> do
            children <- sortOn (TE.encodeUtf8 . fst) <$> listDirectory path
            kept <- mapM (keepChild (depth + 1) path) children
            pure (NAR.NarDirectory (catMaybes kept))
          -- A device, a pipe or a socket, which a NAR cannot hold, refused
          -- as upstream's dump refuses it (@dumpPath@ in archive.cc).
          _ -> throwEvalError ("file '" <> path <> "' has an unsupported type")
    keepChild childDepth parent (name, listedType) = do
      let childPath = parent <> "/" <> name
      childType <- entryFileType childPath listedType
      keep <- filterAccepts childPath childType
      if keep
        then Just . (,) (TE.encodeUtf8 name) <$> buildEntry childDepth childPath childType
        else pure Nothing
    -- The filter's answer must be a Boolean, refused otherwise under
    -- upstream's line of context for it (@callPathFilter@ in primops.cc).
    filterAccepts path fileType = do
      partial <- applyValue filterFn (mkStr path)
      result <- applyValue partial (mkStr fileType)
      addErrorTrace "while evaluating the return value of the path filter function" (expectBool result)

-- ---------------------------------------------------------------------------
-- Builtin implementations - filterSource
-- ---------------------------------------------------------------------------

-- | @builtins.filterSource filter path@ - copy a path to the store,
-- filtering entries via a predicate.  The filter function receives
-- @(path, type)@ where type is @"regular"@, @"directory"@, @"symlink"@,
-- or @"unknown"@.  Equivalent to @builtins.path@ with a filter and the
-- source's basename as the store name.  @prim_filterSource@ coerces the
-- path before it forces the filter, and realises the path's context only
-- after both, in addPath (primops.cc), so the filter is taken unforced.
builtinFilterSource :: (MonadEval m) => BuiltinArg -> NixValue -> m NixValue
builtinFilterSource filterArg pathVal = do
  (path, ctx) <- coerceToPathWithContext "builtins.filterSource" pathVal
  filterFn <- forceFunctionArg filterArg
  addingPath path ctx (filterSourceInto filterFn path)

filterSourceInto :: (MonadEval m) => NixValue -> Text -> Set.Set StorePath -> m NixValue
filterSourceInto filterFn path refs = do
  narBytes <- filteredSourceNar filterFn path
  storePathText <- addSourceNar (canonBaseName path) refs Nothing narBytes
  pure (storePathString storePathText)
