-- | The resolution passes run over a parsed expression before it is
-- evaluated: variables to positional slots, and relative path literals to
-- absolute ones.
--
-- Variable resolution is upstream's bindVars.  Every variable is bound
-- before anything is evaluated, and one that no enclosing scope binds and
-- no enclosing @with@ could supply fails the whole expression then, even on
-- a branch evaluation would never take.  Of several, the one failed is the
-- first upstream binds: a set's and a @let@'s bindings, and a set
-- pattern's defaults, in the order of their names' symbols (a t'SymbolOrder'),
-- the right operand of @>@ and @<=@ before the left, as upstream's parser
-- swaps them, and a select's default before its dynamic names.
--
-- Lambda formals and eligible let\/rec bindings get positional
-- (de Bruijn-style) indices via 'LexicalScope' and become 'EResolvedVar'.
-- Let\/rec blocks with dynamic keys, and a recursive set binding
-- @__overrides@, fall back to 'NameBarrier' (name-based lookup at
-- runtime), as do the names bound around the whole expression, but for
-- @true@, @false@ and @null@ bound by the base environment, which become
-- their literals.
-- A name only a @with@ could supply becomes 'EWithVar'.
--
-- Upstream's parser turns @-@, @*@, @/@, negation and the comparisons
-- into calls of the builtins @__sub@, @__mul@, @__div@ and @__lessThan@,
-- each named by a variable, which binds as any other does.  Where it
-- binds to the base environment's builtin, the operator stays, and the
-- evaluator runs it as the builtin; otherwise it becomes the call upstream
-- builds, of whatever the variable resolves to.
--
-- Path resolution rewrites a relative path literal to an absolute one, so
-- what it names is fixed by the file it was written in.
--
-- Both are called once at parse time ('Nix.Parser.parseNix').
module Nix.Expr.Resolve
  ( SymbolOrder (..),
    UnboundVariable (..),
    resolveVars,
    resolveVarsIn,
    resolveRelativePaths,
    undefinedVariableMessage,

    -- * The names bound around every expression
    staticGlobalNames,
    impureOnlyGlobalNames,
    fetchTreeGlobalName,
  )
where

import Data.Function (on)
import Data.List (sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Expr.Types
import System.FilePath (isRelative, (</>))

-- | Scope entry for static variable resolution.
data ScopeEntry
  = -- | Lambda formals: name -> positional index.
    LexicalScope !(Map Text Int)
  | -- | Names looked up by name at runtime: a let\/rec block's bindings, and
    -- a @scopedImport@ scope's above 'GlobalNames'.
    NameBarrier !(Set Text)
  | -- | The names the base environment binds, at the bottom of the stack:
    -- looked up by name at runtime as those of a 'NameBarrier' are, but
    -- for the constants upstream binds there ('globalConstant'), which are
    -- read as their literals.
    GlobalNames !(Set Text)
  | -- | Marks a with-scope boundary on the stack.
    -- Does NOT increment the de Bruijn level (with doesn't create a
    -- parent env level at runtime).  Variables bound by no 'LexicalScope'
    -- or 'NameBarrier' anywhere on the stack are upgraded to 'EWithVar'
    -- when at least one WithBarrier encloses them; lexical bindings and
    -- globals always win over with-scopes.
    WithBarrier

-- | The order of two names' symbols in the table the source is parsed
-- into, which is the order upstream holds a set's and a @let@'s
-- attributes and a set pattern's formals in, and so binds them in.
newtype SymbolOrder = SymbolOrder (Text -> Text -> Ordering)

-- | A variable no scope binds and no @with@ could supply: the position
-- its name is written at, if it is written ('EVar'), and the name, as
-- upstream's @UndefinedVarError@ reports it (@ExprVar::bindVars@ in
-- nixexpr.cc).
data UnboundVariable = UnboundVariable !(Maybe SrcPos) !Text
  deriving (Eq, Show)

-- | Bind every variable in an expression, given the order of its names'
-- symbols and the names the base environment binds around it
-- ('staticGlobalNames', less 'impureOnlyGlobalNames' under @pure-eval@, and
-- with 'fetchTreeGlobalName' while its feature is on).
-- Replaces 'EVar' with 'EResolvedVar' where a lambda formal or an
-- eligible let\/rec binding binds the variable, with 'EWithVar' where only
-- an enclosing @with@ could, and with a literal where it names one of the
-- base environment's constants ('globalConstant').  Each of @-@, @*@, @/@,
-- negation and the comparisons, which upstream's parser turns into a call
-- of a builtin by its name, becomes that call where the name does not
-- resolve to the base environment's builtin ('operatorFunction').  'Left'
-- is the first unbound variable upstream's binding meets.
resolveVars :: SymbolOrder -> Set Text -> Expr -> Either UnboundVariable Expr
resolveVars order globals = resolve order [GlobalNames globals]

-- | 'resolveVars' for an expression a @scopedImport@ scope's names are
-- bound around, over the base environment's, as upstream's
-- @prim_scopedImport@ binds them in a static environment of their own
-- (primops.cc): a constant's name the scope binds is the scope's.
resolveVarsIn :: SymbolOrder -> Set Text -> Set Text -> Expr -> Either UnboundVariable Expr
resolveVarsIn order scope globals = resolve order [NameBarrier scope, GlobalNames globals]

-- | The constants upstream's base environment binds as names, which its
-- lexer reads as identifiers (@createBaseEnv@ in primops.cc): a variable
-- naming one there is its value whenever it is read, so it is read as
-- the literal.
globalConstant :: Text -> Maybe NixAtom
globalConstant "true" = Just (NixBool True)
globalConstant "false" = Just (NixBool False)
globalConstant "null" = Just NixNull
globalConstant _ = Nothing

-- | Upstream's wording for a variable nothing binds, the same whether
-- binding finds it before evaluation or a @with@ lookup misses it during
-- (UndefinedVarError in ExprVar::bindVars and in lookupVar).
undefinedVariableMessage :: Text -> Text
undefinedVariableMessage name = "undefined variable '" <> name <> "'"

-- | Walk the AST, maintaining a scope stack.
resolve :: SymbolOrder -> [ScopeEntry] -> Expr -> Either UnboundVariable Expr
resolve order stack expr = case expr of
  ELit _ -> Right expr
  EStr parts -> EStr <$> traverse (resolvePart order stack) parts
  EIndStr parts -> EIndStr <$> traverse (resolvePart order stack) parts
  EPathStr headPiece parts -> EPathStr headPiece <$> traverse (resolvePart order stack) parts
  EVar pos name -> resolveVar stack pos name
  EResolvedVar _ _ -> Right expr
  EPos _ -> Right expr
  EAttrs True bindings _captureInfo
    | allStaticSingleKey bindings && not (bindsOverrides bindings) ->
        -- Positional: all bindings are single static keys or inherits.  A
        -- set binding @__overrides@ is looked up by name instead, as its
        -- frame is scoped so that an override reaches every reader.
        let innerStack = lexicalScopeFromBindings bindings : stack
         in recAttrs <$> inBindingOrder order (resolveLetBinding order stack innerStack) bindings
    | otherwise ->
        -- Fallback: dynamic keys, or __overrides - use NameBarrier.  Bindings
        -- resolve against newStack (siblings visible), but a plain @inherit x@
        -- must reference the OUTER scope - resolveLetBinding handles that, so
        -- the barrier does not turn @inherit x@ into a self-reference.
        let newStack = NameBarrier (collectBindingNames bindings) : stack
         in recAttrs <$> inBindingOrder order (resolveLetBinding order stack newStack) bindings
  EAttrs False bindings _captureInfo ->
    -- Non-recursive: bindings use the outer scope.
    (\resolved -> EAttrs False resolved NoCaptureInfo) <$> inBindingOrder order (resolveBinding order stack) bindings
  EList elems -> EList <$> traverse (resolve order stack) elems
  ESelect target path defExpr ->
    -- The default is bound before the path's dynamic names, as
    -- upstream's @ExprSelect::bindVars@ binds them.
    (\resolvedTarget resolvedDefault resolvedPath -> ESelect resolvedTarget resolvedPath resolvedDefault)
      <$> resolve order stack target
      <*> traverse (resolve order stack) defExpr
      <*> traverse (resolveSegment order stack) path
  EHasAttr target path ->
    EHasAttr <$> resolve order stack target <*> traverse (resolveKey order stack) path
  EApp f x -> EApp <$> resolve order stack f <*> resolve order stack x
  ELambda pos formals body _captures ->
    let newStack = lexicalScopeFromFormals formals : stack
     in (\resolvedFormals resolvedBody -> ELambda pos resolvedFormals resolvedBody NoCaptureInfo)
          <$> resolveFormalsDefaults order newStack formals
          <*> resolve order newStack body
  ELet bindings body _captureInfo
    | allStaticSingleKey bindings ->
        -- Positional: all bindings are single static keys or inherits.
        let innerStack = lexicalScopeFromBindings bindings : stack
         in letIn
              <$> inBindingOrder order (resolveLetBinding order stack innerStack) bindings
              <*> resolve order innerStack body
    | otherwise ->
        -- Fallback: dynamic keys - use NameBarrier.  As above,
        -- resolveLetBinding resolves a plain @inherit x@ against the outer scope
        -- so the barrier does not make @x@ self-referential.  A dynamic
        -- binding, which only an AST built outside the parser holds, is left
        -- as it is: upstream's @ExprLet::bindVars@ binds the static names and
        -- the body alone (nixexpr.cc), and its @ExprLet::eval@ never evaluates
        -- the dynamic one.
        let newStack = NameBarrier (collectBindingNames bindings) : stack
            staticOnly dynamic@(NamedBinding _ (DynamicKey _) _) = Right dynamic
            staticOnly binding = resolveLetBinding order stack newStack binding
         in letIn
              <$> inBindingOrder order staticOnly bindings
              <*> resolve order newStack body
  EIf c t f -> EIf <$> resolve order stack c <*> resolve order stack t <*> resolve order stack f
  EWithVar _ -> Right expr
  EWith scope body ->
    -- Push WithBarrier for the body so that unresolved names
    -- inside a with-scope are upgraded to EWithVar.
    EWith <$> resolve order stack scope <*> resolve order (WithBarrier : stack) body
  EAssert shown cond body ->
    EAssert shown <$> resolve order stack cond <*> resolve order stack body
  EUnary OpNot operand -> EUnary OpNot <$> resolve order stack operand
  EUnary OpNegate operand -> do
    -- @-e@ is @__sub 0 e@.
    function <- operatorFunction stack subVariable
    resolved <- resolve order stack operand
    pure $ case function of
      BaseBuiltin -> EUnary OpNegate resolved
      BoundFunction called -> callOf called (ELit (NixInt 0)) resolved
  EBinary op l r -> case builtinCallOf op of
    Nothing -> EBinary op <$> resolve order stack l <*> resolve order stack r
    Just (BuiltinCall name negation passedFirst) -> do
      -- The call binds its function, then its arguments in the order it
      -- passes them.
      function <- operatorFunction stack name
      let (first, second) = inCallOrder passedFirst (l, r)
      resolvedFirst <- resolve order stack first
      resolvedSecond <- resolve order stack second
      pure $ case function of
        BaseBuiltin -> uncurry (EBinary op) (inCallOrder passedFirst (resolvedFirst, resolvedSecond))
        BoundFunction called -> negated negation (callOf called resolvedFirst resolvedSecond)
  where
    callOf called first = EApp (EApp called first)
    recAttrs resolved = EAttrs True resolved NoCaptureInfo
    letIn resolved body = ELet resolved body NoCaptureInfo
    negated Unnegated = id
    negated Negated = EUnary OpNot

-- | The variables the calls upstream's parser makes of operators name:
-- its @sub@, @mul@, @div@ and @lessThan@ symbols.
subVariable, mulVariable, divVariable, lessThanVariable :: Text
subVariable = "__sub"
mulVariable = "__mul"
divVariable = "__div"
lessThanVariable = "__lessThan"

-- | The call of a builtin upstream's parser makes of a binary operator
-- it has no expression of its own for (the @expr_op@ rules of parser.y):
-- the variable naming the builtin, whether the call is the argument of a
-- @!@, and the operand it passes first.
data BuiltinCall = BuiltinCall !Text !Negation !Operand

-- | Whether the call of a builtin an operator is made of is the argument
-- of a @!@ (an @ExprOpNot@), as @<=@ and @>=@ are.
data Negation = Unnegated | Negated

-- | An operand of a binary operator.
data Operand = LeftOperand | RightOperand

-- | The call of a builtin upstream's parser makes of a binary operator,
-- or 'Nothing' for an operator it has an expression of its own for, which
-- holds its left operand first.  @a > b@ is @__lessThan b a@ and @a <= b@
-- is @!(__lessThan b a)@, so the right operand is passed first; @a >= b@
-- is @!(__lessThan a b)@.
builtinCallOf :: BinaryOp -> Maybe BuiltinCall
builtinCallOf op = case op of
  OpSub -> Just (BuiltinCall subVariable Unnegated LeftOperand)
  OpMul -> Just (BuiltinCall mulVariable Unnegated LeftOperand)
  OpDiv -> Just (BuiltinCall divVariable Unnegated LeftOperand)
  OpLt -> Just (BuiltinCall lessThanVariable Unnegated LeftOperand)
  OpGt -> Just (BuiltinCall lessThanVariable Unnegated RightOperand)
  OpLte -> Just (BuiltinCall lessThanVariable Negated RightOperand)
  OpGte -> Just (BuiltinCall lessThanVariable Negated LeftOperand)
  OpAdd -> Nothing
  OpAnd -> Nothing
  OpOr -> Nothing
  OpImpl -> Nothing
  OpEq -> Nothing
  OpNeq -> Nothing
  OpConcat -> Nothing
  OpUpdate -> Nothing

-- | A binary operator's operands in the order a call passes them, given
-- them as written, the operand passed first; and back, as the swap is its
-- own inverse.
inCallOrder :: Operand -> (a, a) -> (a, a)
inCallOrder LeftOperand operands = operands
inCallOrder RightOperand (left, right) = (right, left)

-- | What the call of a builtin an operator is made of calls.
data OperatorFunction
  = -- | The base environment's builtin, which the operator runs.
    BaseBuiltin
  | -- | The variable some other binding of the name makes, which the
    -- operator calls.
    BoundFunction !Expr

-- | The function the call of a builtin an operator is made of calls: its
-- variable resolved as any other, with no position, as upstream's parser
-- makes the variable with none.  Where that is the base environment's
-- builtin the operator runs it.  Elsewhere it is the binding of a scope
-- above the base environment, a name only a @with@ could supply, or, with
-- neither, an undefined variable; only base names that lack the builtin's
-- name leave the last two.
operatorFunction :: [ScopeEntry] -> Text -> Either UnboundVariable OperatorFunction
operatorFunction stack name = case findBinder stack name of
  GlobalBinder -> Right BaseBuiltin
  binder@SlotBinder {} -> bound binder
  binder@NameBinder -> bound binder
  binder@WithBinder -> bound binder
  binder@NoBinder -> bound binder
  where
    bound binder = BoundFunction <$> variableBoundBy binder Nothing name

-- | Resolve a variable by what binds it ('findBinder', 'variableBoundBy').
resolveVar :: [ScopeEntry] -> Maybe SrcPos -> Text -> Either UnboundVariable Expr
resolveVar stack pos name = variableBoundBy (findBinder stack name) pos name

-- | A variable, at the position given, as what binds it makes it: a
-- 'LexicalScope' makes it 'EResolvedVar', a 'NameBarrier' or the globals
-- an 'EVar' (name-based lookup at runtime), but for a constant of the
-- base environment ('globalConstant'), and only a @with@ an 'EWithVar'.
-- With none to supply it, the name is undefined, an t'UnboundVariable' at
-- the position.
variableBoundBy :: Binder -> Maybe SrcPos -> Text -> Either UnboundVariable Expr
variableBoundBy binder pos name = case binder of
  SlotBinder level idx -> Right (EResolvedVar level idx)
  NameBinder -> Right (EVar pos name)
  GlobalBinder -> Right (maybe (EVar pos name) ELit (globalConstant name))
  WithBinder -> Right (EWithVar name)
  NoBinder -> Left (UnboundVariable pos name)

-- | What binds a name, as the scope stack says ('findBinder').
data Binder
  = -- | A 'LexicalScope', at a level and an index.
    SlotBinder !Int !Int
  | -- | A 'NameBarrier'.
    NameBinder
  | -- | The names bound around the whole expression ('GlobalNames').
    GlobalBinder
  | -- | No scope, but an enclosing @with@ might supply it.
    WithBinder
  | -- | Nothing.
    NoBinder

-- | What binds a name, found by walking the scope stack.
--
-- The level counts how many scope entries we've crossed (each corresponds
-- to one parent hop at runtime).  A 'LexicalScope' and a 'NameBarrier'
-- are LEXICAL bindings, so a hit ends the walk no matter how many
-- 'WithBarrier's were crossed on the way out - in Nix a with-scope never
-- shadows a binding introduced by other means.  That includes the globals
-- at the bottom of the stack: like C++ Nix's staticBaseEnv, a global
-- (@map@, @toString@, @builtins@, ...) binds at parse time, so
-- @with { map = 42; }; map@ is the builtin upstream and here.
--
-- Only a name bound by NEITHER is left to a @with@, and only under one.
findBinder :: [ScopeEntry] -> Text -> Binder
findBinder fullStack name = go fullStack 0 False
  where
    go [] _ crossedWith
      | crossedWith = WithBinder
      | otherwise = NoBinder
    go (LexicalScope scope : rest) level crossedWith =
      case Map.lookup name scope of
        Just idx -> SlotBinder level idx
        Nothing -> go rest (level + 1) crossedWith
    go (NameBarrier names : rest) level crossedWith
      | Set.member name names = NameBinder
      | otherwise = go rest (level + 1) crossedWith
    go (GlobalNames names : rest) level crossedWith
      | Set.member name names = GlobalBinder
      | otherwise = go rest (level + 1) crossedWith
    -- WithBarrier does NOT increment level (with doesn't create an env
    -- level at runtime); it only records that an enclosing with exists.
    go (WithBarrier : rest) level _ = go rest level True

-- | The names upstream binds in its base environment by default, which is
-- every name the root environment ('Nix.Builtins.builtinEnv') binds and
-- every name binding accepts with nothing else in scope.  Upstream installs
-- each primop and constant under the name it registers (@addPrimOp@ and
-- @addConstant@, eval.cc at 2.24.9) and under that name less a @__@ prefix
-- in @builtins@, so @__typeOf@ and @builtins.typeOf@ are one value.  The
-- set is @createBaseEnv@'s (primops.cc) with every @RegisterPrimOp@ not
-- gated on an experimental feature, which leaves out @__fetchClosure@,
-- @__outputOf@ and @fetchTree@, and with @__importNative@ and @__exec@,
-- which need @allow-unsafe-native-code-during-evaluation@, left out too.
-- It holds the three flake builtins, which upstream's @nix@ adds to every
-- evaluator it makes whatever the features (@configureEvalSettings@ in
-- libflake's settings.cc, the @extraPrimOps@ in @createBaseEnv@, at
-- 2.36.0).
-- 'impureOnlyGlobalNames' are dropped from it under @pure-eval@.
--
-- A name here is never a with-variable: the global binds at parse time and
-- an enclosing @with@ cannot shadow it.  @fetchurl@ and @toFile@ are
-- @__@-prefixed upstream, so nixpkgs' @with pkgs; fetchurl@ binds
-- @pkgs.fetchurl@.
--
-- Layering keeps this module from importing "Nix.Builtins", which builds
-- the root environment from this set; a test checks it against the list
-- recorded from upstream's source.
staticGlobalNames :: Set Text
staticGlobalNames =
  Set.fromList (unprefixedGlobals ++ map ("__" <>) prefixedGlobals)
  where
    unprefixedGlobals =
      [ "abort",
        "baseNameOf",
        "break",
        "builtins",
        "derivation",
        "derivationStrict",
        "dirOf",
        "false",
        "fetchGit",
        "fetchMercurial",
        "fetchTarball",
        "fromTOML",
        "import",
        "isNull",
        "map",
        "null",
        "placeholder",
        "removeAttrs",
        "scopedImport",
        "throw",
        "toString",
        "true"
      ]
    prefixedGlobals =
      [ "add",
        "addDrvOutputDependencies",
        "addErrorContext",
        "all",
        "any",
        "appendContext",
        "attrNames",
        "attrValues",
        "bitAnd",
        "bitOr",
        "bitXor",
        "catAttrs",
        "ceil",
        "compareVersions",
        "concatLists",
        "concatMap",
        "concatStringsSep",
        "convertHash",
        "currentSystem",
        "currentTime",
        "deepSeq",
        "div",
        "elem",
        "elemAt",
        "fetchurl",
        "filter",
        "filterSource",
        "findFile",
        "flakeRefToString",
        "floor",
        "foldl'",
        "fromJSON",
        "functionArgs",
        "genList",
        "genericClosure",
        "getAttr",
        "getContext",
        "getEnv",
        "getFlake",
        "groupBy",
        "hasAttr",
        "hasContext",
        "hashFile",
        "hashString",
        "head",
        "intersectAttrs",
        "isAttrs",
        "isBool",
        "isFloat",
        "isFunction",
        "isInt",
        "isList",
        "isPath",
        "isString",
        "langVersion",
        "length",
        "lessThan",
        "listToAttrs",
        "mapAttrs",
        "match",
        "mul",
        "nixPath",
        "nixVersion",
        "parseDrvName",
        "parseFlakeRef",
        "partition",
        "path",
        "pathExists",
        "readDir",
        "readFile",
        "readFileType",
        "replaceStrings",
        "seq",
        "sort",
        "split",
        "splitVersion",
        "storeDir",
        "storePath",
        "stringLength",
        "sub",
        "substring",
        "tail",
        "toFile",
        "toJSON",
        "toPath",
        "toXML",
        "trace",
        "traceVerbose",
        "tryEval",
        "typeOf",
        "unsafeDiscardOutputDependency",
        "unsafeDiscardStringContext",
        "unsafeGetAttrPos",
        "warn",
        "zipAttrsWith"
      ]

-- | Upstream's @impureOnly@ constants, absent from its base environment
-- under @pure-eval@ (@addConstant@, eval.cc at 2.24.9), so binding rejects
-- them there as an undefined variable.
impureOnlyGlobalNames :: Set Text
impureOnlyGlobalNames = Set.fromList ["__currentSystem", "__currentTime"]

-- | The global upstream's base environment holds only while an experimental
-- feature is on, so binding rejects it otherwise.
fetchTreeGlobalName :: Text
fetchTreeGlobalName = "fetchTree"

-- | Build a 'LexicalScope' from lambda formals.
--
-- Index assignment:
--
-- * @FormalName n@ becomes @[0: n]@
-- * @FormalSet [a, b, c] _@ becomes @[0: a, 1: b, 2: c]@ (declaration order)
-- * @FormalNamedSet n [a, b, c] _@ becomes @[0: n, 1: a, 2: b, 3: c]@ (\@ name first)
lexicalScopeFromFormals :: Formals -> ScopeEntry
lexicalScopeFromFormals (FormalName name) =
  LexicalScope (Map.singleton name 0)
lexicalScopeFromFormals (FormalSet formals _) =
  LexicalScope (Map.fromList (zip (map fName formals) [0 ..]))
lexicalScopeFromFormals (FormalNamedSet name formals _) =
  LexicalScope (Map.fromList ((name, 0) : zip (map fName formals) [1 ..]))

-- | Collect all top-level binding names for a 'NameBarrier'.
collectBindingNames :: [Binding] -> Set Text
collectBindingNames = foldl' addNames Set.empty
  where
    addNames acc (NamedBinding _ (StaticKey name) _) = Set.insert name acc
    addNames acc (NamedBinding {}) = acc
    addNames acc (Inherit _ name _) = Set.insert name acc
    addNames acc (InheritFrom _ names) = foldl' (flip Set.insert) acc [name | InheritedName _ name <- names]

-- | Resolve variables inside string parts.
resolvePart :: SymbolOrder -> [ScopeEntry] -> StringPart -> Either UnboundVariable StringPart
resolvePart _ _ p@(StrLit _) = Right p
resolvePart _ _ p@(StrEsc _) = Right p
resolvePart order stack (StrInterp e) = StrInterp <$> resolve order stack e

-- | Resolve variables inside attribute keys.
resolveKey :: SymbolOrder -> [ScopeEntry] -> AttrKey -> Either UnboundVariable AttrKey
resolveKey _ _ k@(StaticKey _) = Right k
resolveKey order stack (DynamicKey e) = DynamicKey <$> resolve order stack e

-- | Resolve variables inside a select's segment; the name a computed one
-- prints as stays the parser's.
resolveSegment :: SymbolOrder -> [ScopeEntry] -> SelectSegment -> Either UnboundVariable SelectSegment
resolveSegment _ _ segment@(StaticSegment _) = Right segment
resolveSegment order stack (DynamicSegment shown e) = DynamicSegment shown <$> resolve order stack e

-- | Resolve variables inside a non-recursive set's binding.  The set adds
-- no env level, so an inherited variable resolves where the set stands,
-- like every other value.
resolveBinding :: SymbolOrder -> [ScopeEntry] -> Binding -> Either UnboundVariable Binding
resolveBinding order stack (NamedBinding pos key bodyExpr) =
  NamedBinding pos <$> resolveKey order stack key <*> resolve order stack bodyExpr
resolveBinding order stack (Inherit pos name var) = Inherit pos name <$> resolve order stack var
resolveBinding order stack (InheritFrom fromExpr names) =
  (`InheritFrom` names) <$> resolve order stack fromExpr

-- | Check if all bindings are eligible for positional resolution:
-- each binding must be either a static key or an inherit.  Blocks with
-- dynamic keys (@${expr} = val@) are ineligible and fall back to
-- 'NameBarrier'.
allStaticSingleKey :: [Binding] -> Bool
allStaticSingleKey = all isEligible
  where
    isEligible (NamedBinding _ (StaticKey _) _) = True
    isEligible (Inherit {}) = True
    isEligible (InheritFrom _ _) = True
    isEligible _ = False

-- | Build a 'LexicalScope' from let\/rec bindings, assigning positional
-- indices in declaration order.  Inherits are expanded in-place (each
-- inherited name gets its own index).  Later duplicates win (via
-- 'Map.fromList' right-bias), matching Nix's last-definition-wins
-- semantics.
lexicalScopeFromBindings :: [Binding] -> ScopeEntry
lexicalScopeFromBindings bindings =
  LexicalScope (Map.fromList (zip names [0 ..]))
  where
    names = concatMap bindingNames bindings
    bindingNames (NamedBinding _ (StaticKey name) _) = [name]
    bindingNames (Inherit _ name _) = [name]
    bindingNames (InheritFrom _ inheritNames) = [name | InheritedName _ name <- inheritNames]
    -- Unreachable: allStaticSingleKey guards this path.
    bindingNames _ = []

-- | Resolve bindings in a let\/rec block, for both the positional
-- ('LexicalScope') and fallback ('NameBarrier') paths.  Takes two stacks:
-- @outerStack@ (before the block) and @innerStack@ (with the block's scope
-- entry pushed).
--
-- Regular bindings resolve their RHS against @innerStack@ (recursive).
-- An @inherit x@ variable resolves against @outerStack@, and the evaluator
-- evaluates it in the enclosing env, as upstream's @ExprAttrs::eval@ and
-- @ExprLet::eval@ evaluate an Inherited attribute (eval.cc at 2.24.9):
-- the inherited name references the enclosing scope, never the block being
-- defined, whose own @x@ would make it a self-reference.
resolveLetBinding :: SymbolOrder -> [ScopeEntry] -> [ScopeEntry] -> Binding -> Either UnboundVariable Binding
resolveLetBinding order _ innerStack (NamedBinding pos key bodyExpr) =
  NamedBinding pos <$> resolveKey order innerStack key <*> resolve order innerStack bodyExpr
resolveLetBinding order _ innerStack (InheritFrom fromExpr names) =
  (`InheritFrom` names) <$> resolve order innerStack fromExpr
resolveLetBinding order outerStack _ (Inherit pos name var) =
  Inherit pos name <$> resolve order outerStack var

-- | Resolve variables inside formal default expressions.
resolveFormalsDefaults :: SymbolOrder -> [ScopeEntry] -> Formals -> Either UnboundVariable Formals
resolveFormalsDefaults _ _ f@(FormalName _) = Right f
resolveFormalsDefaults order stack (FormalSet formals ellipsis) =
  (`FormalSet` ellipsis) <$> inFormalOrder order (resolveFormal order stack) formals
resolveFormalsDefaults order stack (FormalNamedSet name formals ellipsis) =
  (\resolved -> FormalNamedSet name resolved ellipsis) <$> inFormalOrder order (resolveFormal order stack) formals

-- | Bind a set's or a @let@'s bindings in the order upstream binds them
-- (@ExprAttrs::bindVars@ and @ExprLet::bindVars@, nixexpr.cc at 2.24.9 and
-- 2.36.0): the source of each @inherit (...)@ as written, then each named
-- binding by its name's symbol, then each dynamic one as written.  The
-- bindings keep the order they were written in.
inBindingOrder :: SymbolOrder -> (Binding -> Either UnboundVariable Binding) -> [Binding] -> Either UnboundVariable [Binding]
inBindingOrder (SymbolOrder compareNames) = inOrderOf bindingOrder
  where
    bindingOrder left right = case (passOf left, passOf right) of
      ((NamesPass, Just leftName), (NamesPass, Just rightName)) -> compareNames leftName rightName
      ((leftPass, _), (rightPass, _)) -> compare leftPass rightPass
    -- The pass that binds a binding, and the name it binds in the pass
    -- that binds names.
    passOf binding = case binding of
      InheritFrom {} -> (SourcesPass, Nothing)
      Inherit _ name _ -> (NamesPass, Just name)
      NamedBinding _ (StaticKey name) _ -> (NamesPass, Just name)
      NamedBinding _ (DynamicKey _) _ -> (DynamicsPass, Nothing)

-- | The passes of upstream's binding of a set or a @let@, in the order it
-- makes them ('inBindingOrder').
data BindingPass = SourcesPass | NamesPass | DynamicsPass
  deriving (Eq, Ord)

-- | Bind a set pattern's defaults in the order upstream binds them, by
-- their formals' symbols, as its parser sorts the formals
-- (@ExprLambda::bindVars@ in nixexpr.cc, and @validateFormals@).  The
-- formals keep the order they were written in.
inFormalOrder :: SymbolOrder -> (Formal -> Either UnboundVariable Formal) -> [Formal] -> Either UnboundVariable [Formal]
inFormalOrder (SymbolOrder compareNames) = inOrderOf (\left right -> compareNames (fName left) (fName right))

-- | Run an action on each element, giving the results in the list's
-- order, or the failure of the first element to fail in the order given,
-- ties in the list's own order.  The order only decides which failure is
-- given, so it is not taken unless one fails: each action runs once, its
-- result shared by both walks.
inOrderOf :: (a -> a -> Ordering) -> (a -> Either e a) -> [a] -> Either e [a]
inOrderOf ordering act items = case sequenceA results of
  -- A result failed, so the walk in the order given stops at a failure.
  Left _ -> traverse snd (sortBy (ordering `on` fst) (zip items results))
  resolved -> resolved
  where
    results = map act items

-- | Resolve variables inside a single formal's default expression.
resolveFormal :: SymbolOrder -> [ScopeEntry] -> Formal -> Either UnboundVariable Formal
resolveFormal order stack (Formal pos name defExpr) =
  Formal pos name <$> traverse (resolve order stack) defExpr

-- ---------------------------------------------------------------------------
-- Path resolution
-- ---------------------------------------------------------------------------

-- | Rewrite every relative path literal to an absolute one, against the
-- directory of the file the expression was parsed from.
--
-- This is where upstream does it too, and it has to be: a path literal names
-- a location relative to the file it is written in, and nothing downstream
-- of the parser knows which file that was.  Resolving later means resolving
-- against whatever directory happens to be current when the value is forced,
-- which for a literal captured in a closure and forced inside an @import@ is
-- a different file's directory.
--
-- Upstream 2.24 spells it @absPath(path, state->basePath.path.abs())@ in the
-- @PATH@ production and 2.35 spells it @CanonPath(literal,
-- state->basePath.path).abs()@; the two are the same operation.
--
-- A @~\/@ literal is not handled here: it reaches the evaluator, which
-- expands it against the home directory.  Upstream expands it in the parser
-- and has to guard that with a pure-eval check, because reading @HOME@ while
-- parsing is an impurity.
resolveRelativePaths :: FilePath -> Expr -> Expr
resolveRelativePaths dir = goExpr
  where
    goExpr expr = case expr of
      ELit (NixPath p) -> ELit (NixPath (goPath p))
      ELit _ -> expr
      EStr parts -> EStr (map goPart parts)
      EIndStr parts -> EIndStr (map goPart parts)
      -- The head piece of an interpolated path is static text and gets
      -- the same absolutization as a plain literal, for the same
      -- closure-capture reason; the interpolated pieces only recurse.
      EPathStr headPiece parts -> EPathStr (goPath headPiece) (map goPart parts)
      EVar {} -> expr
      EWithVar _ -> expr
      EResolvedVar _ _ -> expr
      EPos _ -> expr
      EAttrs isRec bindings captureInfo -> EAttrs isRec (map goBinding bindings) captureInfo
      EList elems -> EList (map goExpr elems)
      -- A path literal in a printed name is the literal as written, as
      -- one in an assert's printed condition is.
      ESelect target path mDef -> ESelect (goExpr target) (map goSegment path) (fmap goExpr mDef)
      EHasAttr target path -> EHasAttr (goExpr target) (map goKey path)
      EApp f x -> EApp (goExpr f) (goExpr x)
      ELambda pos formals body captures -> ELambda pos (goFormals formals) (goExpr body) captures
      ELet bindings body captureInfo -> ELet (map goBinding bindings) (goExpr body) captureInfo
      EIf c t f -> EIf (goExpr c) (goExpr t) (goExpr f)
      EWith scope body -> EWith (goExpr scope) (goExpr body)
      -- A path literal in the printed condition is the literal as
      -- written, and prints as the path it names from this file.
      EAssert shown cond body -> EAssert (map goShown shown) (goExpr cond) (goExpr body)
      EUnary op e -> EUnary op (goExpr e)
      EBinary op l r -> EBinary op (goExpr l) (goExpr r)

    goPart part = case part of
      StrLit _ -> part
      StrEsc _ -> part
      StrInterp e -> StrInterp (goExpr e)

    goBinding binding = case binding of
      NamedBinding pos key e -> NamedBinding pos (goKey key) (goExpr e)
      Inherit pos name var -> Inherit pos name (goExpr var)
      InheritFrom from names -> InheritFrom (goExpr from) names

    goKey key = case key of
      StaticKey _ -> key
      DynamicKey e -> DynamicKey (goExpr e)

    goSegment segment = case segment of
      StaticSegment _ -> segment
      DynamicSegment shown e -> DynamicSegment (map goShown shown) (goExpr e)

    goFormals formals = case formals of
      FormalName _ -> formals
      FormalSet fs ellipsis -> FormalSet (map goFormal fs) ellipsis
      FormalNamedSet n fs ellipsis -> FormalNamedSet n (map goFormal fs) ellipsis

    goFormal (Formal pos n mDef) = Formal pos n (fmap goExpr mDef)

    goShown part = case part of
      ShownText _ -> part
      ShownPath p -> ShownPath (goPath p)

    -- A ~/ literal names a location under the home directory, not one
    -- relative to this file.  Joining it to the base would bury the
    -- tilde mid-path, where nothing expands it and the result names
    -- a directory literally called "~".  The evaluator resolves it
    -- against HOME instead; upstream does it in the parser and has to
    -- guard that with a pure-eval check for reading the environment.
    goPath p
      | homeRelative p = p
      | isRelative (T.unpack p) = T.pack (dir </> T.unpack p)
      | otherwise = p

    homeRelative = T.isPrefixOf "~/"
