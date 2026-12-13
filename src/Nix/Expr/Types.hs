-- | Core AST types for the Nix expression language.
--
-- Every Nix source file parses into an 'Expr'. The AST follows the
-- language grammar, with the desugarings upstream's parser makes: a dotted
-- binding is nested into sets and the sets of one attribute merged
-- ('NamedBinding'), a search path @\<name\>@ becomes a call of
-- @__findFile@, and a legacy @let { ... }@ becomes the select of @body@
-- from a recursive set.
-- The evaluator ("Nix.Eval") reduces expressions to values.
module Nix.Expr.Types
  ( -- * Expressions
    Expr (..),

    -- * Atoms
    NixAtom (..),

    -- * Attribute paths
    AttrPath,
    AttrKey (..),
    SelectSegment (..),

    -- * Source positions
    SourceOrigin (..),
    sourceName,
    stdinName,
    SrcPos (..),

    -- * Bindings
    Binding (..),
    InheritedName (..),
    bindsOverrides,
    overridesName,

    -- * Formals (function parameters)
    Formals (..),
    Formal (..),

    -- * Closure capture info
    CaptureInfo (..),

    -- * Operators
    UnaryOp (..),
    BinaryOp (..),

    -- * String parts (interpolation)
    StringPart (..),

    -- * Printed expressions
    ShownPart (..),

    -- * The keyword @or@
    orName,
  )
where

import Data.ByteString (ByteString)
import Data.Int (Int64)
import Data.Text (Text)

-- | Atomic (literal) values.
data NixAtom
  = NixInt !Int64
  | NixFloat !Double
  | NixBool !Bool
  | NixNull
  | NixUri !Text
  | NixPath !Text
  deriving (Eq, Show)

-- | A part of an interpolated string (@"hello ${name}"@).
data StringPart
  = -- | Literal bytes, the source's with escapes resolved (and, in a
    -- double-quoted string, each line ending read as LF), which are the
    -- bytes the value holds whether or not they are UTF-8.
    StrLit !ByteString
  | -- | Bytes inside an indented string that upstream's lexer emits
    -- without the hasIndentation mark: a resolved escape (@'''@, @''$@,
    -- @''\x@), or a @$@ or @'@ it reads as a token of its own.  Kept
    -- apart from 'StrLit' because the indentation scan skips them (they
    -- only end a line's leading whitespace) while the strip runs over
    -- them as over any literal, so an escaped newline starts a line whose
    -- spaces are stripped but were never measured.
    StrEsc !ByteString
  | -- | Interpolated expression (@${expr}@).
    StrInterp !Expr
  deriving (Eq, Show)

-- | A part of an expression as a message prints it
-- ('Nix.Expr.Show.shownExpr').
data ShownPart
  = -- | Text, printed as it is.
    ShownText !ByteString
  | -- | A path literal as written, a plain one or the head piece of an
    -- interpolated one.  It prints as the path its value holds, and it
    -- comes to that as the literal itself does: a relative one is joined
    -- to its file's directory
    -- ('Nix.Expr.Resolve.resolveRelativePaths') and the evaluator
    -- resolves the rest ('Nix.Eval.Types.resolvePathLiteral').  The
    -- slash a head piece ends in is no part of that path: where
    -- upstream prints one it is text after this part.
    ShownPath !Text
  deriving (Eq, Show)

-- | An attribute key: either a static identifier or a dynamic expression.
data AttrKey
  = -- | Static key: @{ foo = val; }@
    StaticKey !Text
  | -- | Dynamic key: @{ ${expr} = val; }@
    DynamicKey !Expr
  deriving (Eq, Show)

-- | Attribute path: @a.b.c@ is @[StaticKey "a", StaticKey "b", StaticKey "c"]@.
type AttrPath = [AttrKey]

-- | A segment of a select's attribute path: a name, or an expression that
-- computes one, held with that expression as the lines of a failed select
-- print it ('Nix.Expr.Show.selection').
data SelectSegment
  = -- | A name: @s.a@ or @s."a"@.
    StaticSegment !Text
  | -- | A computed name, @s.${e}@ or @s."a${e}"@: the expression as the
    -- parser printed it as it read it, so that a variable is printed by
    -- the name 'Nix.Expr.Resolve.resolveVars' replaces, and the
    -- expression.
    DynamicSegment ![ShownPart] !Expr
  deriving (Eq, Show)

-- | Where parsed source came from, which decides what a position in it
-- reports: upstream's positions make the same split (@Pos::Origin@,
-- position.hh at 2.24.9), and only one in a file names a file.
data SourceOrigin
  = -- | A file, by the path it was read from.
    SourceFile !Text
  | -- | Text with no file behind it (an @--expr@ argument), by the name
    -- its parse errors give it.
    SourceText !Text
  | -- | Standard input, read for a @-@ argument: text with no file behind
    -- it that its positions and parse errors name 'stdinName', as
    -- upstream's @Pos::Stdin@ is named.
    SourceStdin
  deriving (Eq, Show)

-- | The name a parse error in the source gives it.
sourceName :: SourceOrigin -> Text
sourceName (SourceFile path) = path
sourceName (SourceText name) = name
sourceName SourceStdin = stdinName

-- | The name upstream gives standard input in a position (@Pos::print@ in
-- position.cc): @stdin@ in guillemets (U+00AB, U+00BB), written as
-- escapes to keep the source ASCII.
stdinName :: Text
stdinName = "\x00ABstdin\x00BB"

-- | A point in parsed source: where the source came from, and the 1-based
-- line and column (in bytes) the lexer gives the token there.
data SrcPos
  = SrcPos
      -- | Where the source came from.
      !SourceOrigin
      -- | The line.
      {-# UNPACK #-} !Int
      -- | The column.
      {-# UNPACK #-} !Int
  deriving (Eq, Show)

-- | A binding in an attribute set or let expression, at the position of
-- the attribute path or name that defines it.
data Binding
  = -- | @key = expr;@.  One key, as upstream's @ExprAttrs@ holds one name
    -- per definition (nixexpr.hh at 2.24.9): the parser hoists a dotted
    -- @a.b.c = v;@ into @a = { b = { c = v; }; };@ the way upstream's
    -- @addAttr@ does (parser-state.hh), so no binding carries a path.
    -- Every level of the hoisted path is at the path's first key, as
    -- upstream gives each the position of the whole path.
    NamedBinding !SrcPos !AttrKey !Expr
  | -- | One name of @inherit x y;@: the attribute and the variable it
    -- copies, which is bound and evaluated in the scope around the binding
    -- set rather than in the set itself, so @rec { inherit x; }@ does not
    -- name itself.  Upstream's parser builds the same pair: an attribute of
    -- kind Inherited holding an ExprVar.
    Inherit !SrcPos !Text !Expr
  | -- | @inherit (from) x y;@
    InheritFrom !Expr ![InheritedName]
  deriving (Eq, Show)

-- | One name of an @inherit (from) ...@ clause, at the position it is
-- written.
data InheritedName = InheritedName !SrcPos !Text
  deriving (Eq, Show)

-- | A single formal parameter with optional default, at the position its
-- name is written, as upstream's @Formal@ holds one (nixexpr.hh).
data Formal = Formal
  { fPos :: !SrcPos,
    fName :: !Text,
    fDefault :: !(Maybe Expr)
  }
  deriving (Eq, Show)

-- | Function parameter pattern.
data Formals
  = -- | Single identifier: @x: body@
    FormalName !Text
  | -- | Attribute set pattern with optional ellipsis: @{ a, b }: body@
    FormalSet ![Formal] !Bool
  | -- | Named set pattern: @args\@{ a, b }: body@
    FormalNamedSet !Text ![Formal] !Bool
  deriving (Eq, Show)

-- | Closure capture information for lambda trimming.
--
-- After 'Nix.Expr.ClosureTrim.trimClosures', lambdas that hold no 'EVar'
-- and reference their outer scope carry a 'Captures' list.  At eval time
-- this drives extraction of exactly those thunks into a flat t'Nix.Eval.Types.Env',
-- breaking the retention chain to the full parent scope.
data CaptureInfo
  = -- | No capture analysis performed (lambda untrimmed).
    NoCaptureInfo
  | -- | Sorted list of @(level, index)@ pairs to extract from the parent env.
    Captures ![(Int, Int)]
  | -- | Like 'Captures', but the trimmed env keeps the with-scopes of the
    -- env it is made in ('Nix.Eval.Types.envWithScopesRaw'), so that
    -- 'EWithVar' references can still be resolved.
    CapturesWithScopes ![(Int, Int)]
  deriving (Eq, Show)

-- | Unary operators.
data UnaryOp
  = OpNot
  | OpNegate
  deriving (Bounded, Enum, Eq, Show)

-- | Binary operators.
data BinaryOp
  = OpAdd
  | OpSub
  | OpMul
  | OpDiv
  | OpAnd
  | OpOr
  | OpImpl
  | OpEq
  | OpNeq
  | OpLt
  | OpLte
  | OpGt
  | OpGte
  | OpConcat
  | OpUpdate
  deriving (Bounded, Enum, Eq, Show)

-- | The Nix expression AST.
--
-- This covers the full Nix language as documented in the Nix manual.
-- Every constructor is strict in its children to prevent thunk buildup
-- during parsing.
data Expr
  = -- | Literal value.
    ELit !NixAtom
  | -- | String with possible interpolations.
    EStr ![StringPart]
  | -- | Indented string (double single-quoted).
    EIndStr ![StringPart]
  | -- | Path literal with interpolations (@.\/${v}\/x@): the literal
    -- head piece, text because a relative one is joined to the base
    -- directory ('Nix.Expr.Resolve.resolveRelativePaths'), and the pieces
    -- after it.  Evaluates to a path: the pieces concatenate with
    -- no separator, each interpolation coerced as a path segment (a path
    -- contributes its text without a store copy; a string carrying
    -- store-path context is refused), and the whole is canonicalized.
    -- Upstream's parser makes one @ExprConcatStrings@ of the head and
    -- the pieces (parser.y), and the parser here gives the text among
    -- them as the tokens upstream's lexer reads, a part each.
    EPathStr !Text ![StringPart]
  | -- | Variable reference, at the position its name is written, which an
    -- undefined variable is reported at (@ExprVar@, nixexpr.hh), or at none
    -- for a variable made rather than read: a search path's @__findFile@
    -- and @__nixPath@, and the name of the builtin an operator calls
    -- ('Nix.Expr.Resolve.resolveVars').
    EVar !(Maybe SrcPos) !Text
  | -- | Attribute set: @{ bindings }@ or @rec { bindings }@.
    --
    -- The 'CaptureInfo' field is populated by 'Nix.Expr.ClosureTrim.trimClosures'
    -- for recursive attr sets after variable resolution.  Non-recursive sets
    -- always carry 'NoCaptureInfo'.
    EAttrs !Bool ![Binding] !CaptureInfo
  | -- | List: @[ e1 e2 e3 ]@.
    EList ![Expr]
  | -- | Attribute selection: @expr.attrpath@ or @expr.attrpath or default@.
    ESelect !Expr ![SelectSegment] !(Maybe Expr)
  | -- | Has attribute: @expr ? attrpath@.
    EHasAttr !Expr !AttrPath
  | -- | Function application: @f x@.
    --
    -- A simple expression followed by @or@ is called with the variable
    -- 'orName', and that call stands apart: where upstream's parser adds an
    -- argument to the call in function position, however it was written, it
    -- builds a new call around an @or@, so @(f a) or@ is a call of a call
    -- and the arguments after the @or@ join the outer one, as a failed
    -- assert's message shows ('Nix.Expr.Show.shownExpr').  The parser makes
    -- the variable @or@ as an argument nowhere else, as @or@ is no
    -- identifier (an @inherit@ makes one only as a binding's value), so an
    -- application of it is such a call, and the tree keeps the boundary in
    -- that argument.  A node of its own would make resolution, closure
    -- trimming and the compiler each carry a case that does what an
    -- application does.
    EApp !Expr !Expr
  | -- | Lambda: @formals: body@, written at the position of its first
    -- token.
    --
    -- The 'CaptureInfo' field is populated by 'Nix.Expr.ClosureTrim.trimClosures'
    -- after variable resolution.  'NoCaptureInfo' means untrimmed (eval
    -- captures the full parent env); 'Captures' lists exactly which outer
    -- slots to extract into a flat env.
    ELambda !SrcPos !Formals !Expr !CaptureInfo
  | -- | Let binding: @let bindings in body@.
    --
    -- The 'CaptureInfo' field is populated by 'Nix.Expr.ClosureTrim.trimClosures'
    -- after variable resolution.  Positional let blocks that hold no 'EVar'
    -- and reference their parent scope carry a 'Captures' list; at eval time
    -- this drives construction of a trimmed parent env.
    ELet ![Binding] !Expr !CaptureInfo
  | -- | If-then-else: @if cond then t else f@.
    EIf !Expr !Expr !Expr
  | -- | With expression: @with expr; body@.
    EWith !Expr !Expr
  | -- | Assert: @assert cond; body@, after the condition as the message of
    -- a failed assert prints it.  The first field is what
    -- 'Nix.Expr.Show.assertion' makes of the condition, which every
    -- assert is made with, the parser's of the condition as it read it:
    -- a variable is printed by the name 'Nix.Expr.Resolve.resolveVars'
    -- replaces.
    EAssert ![ShownPart] !Expr !Expr
  | -- | Unary operator application.
    EUnary !UnaryOp !Expr
  | -- | Binary operator application.
    EBinary !BinaryOp !Expr !Expr
  | -- | @__curPos@, at the position it is written.  Upstream's parser reads
    -- that identifier as a position wherever it is an expression, never as
    -- a variable (@expr_simple@, parser.y at 2.24.9), so no binding of the
    -- name reaches it.  It evaluates to the set @EvalState::mkPos@ makes of
    -- the position (@ExprPos::eval@, eval.cc).
    EPos !SrcPos
  | -- | De Bruijn-style resolved variable: @(level, index)@.
    -- Produced by 'Nix.Expr.Resolve.resolveVars' for variables
    -- bound by lambda formals and by let and rec blocks whose keys are all
    -- static, and renumbered to capture slots by
    -- 'Nix.Expr.ClosureTrim.trimClosures'.  @level@ counts parent-chain hops;
    -- @index@ is the positional slot within that env's slot array.
    EResolvedVar !Int !Int
  | -- | Variable resolved via with-scopes (not lexical).
    -- Produced by 'Nix.Expr.Resolve.resolveVars' for names inside
    -- a @with@ body that are not found in any lexical scope.
    -- At runtime, looked up in the env's with-scopes
    -- ('Nix.Eval.Types.envWithScopesRaw'), and undefined when none has it.
    EWithVar !Text
  deriving (Eq, Show)

-- | Whether a recursive set's bindings bind 'overridesName' statically,
-- as upstream looks for it among a recursive set's static attributes, an
-- inherited one included (@ExprAttrs::eval@ in eval.cc).
bindsOverrides :: [Binding] -> Bool
bindsOverrides = any bindsName
  where
    bindsName binding = case binding of
      NamedBinding _ (StaticKey name) _ -> name == overridesName
      NamedBinding _ (DynamicKey _) _ -> False
      Inherit _ name _ -> name == overridesName
      InheritFrom _ inherited -> overridesName `elem` [name | InheritedName _ name <- inherited]

-- | The attribute a recursive set overrides its own attributes with
-- upstream (@sOverrides@ in eval.cc at 2.24.9, @StaticEvalSymbols@'s
-- @overrides@ in eval.hh at 2.36.0).
overridesName :: Text
overridesName = "__overrides"

-- | The name @or@ spells: that of the attribute an @or@ in an attribute
-- path or an @inherit@ names, and that of the variable a simple expression
-- followed by @or@ is called with ('EApp').
orName :: Text
orName = "or"
