{-# LANGUAGE LambdaCase #-}

-- | An expression as upstream prints one: @Expr::show@ (nixexpr.cc at
-- 2.36.0), which the message of a failed @assert@ names its condition
-- with, and the line of a failed select a name its path computes.
--
-- Upstream prints the tree its parser built, not the source, so what is
-- printed shows that tree's shape: every compound expression is in
-- parentheses, a set's attributes are in the order of their names, and an
-- operator the parser has no node for prints as the call it makes of it,
-- @a - b@ as @(__sub a b)@.  'Expr' keeps a few forms upstream's parser
-- rewrites, and they print as what upstream makes of them: the arithmetic
-- and ordering operators, an application of an application (but for a
-- call with the variable @or@, which is a call of its own), and a string
-- ("Nix.Expr.ParsedString").
--
-- The tree upstream prints is the one its parser built, so the parser
-- here prints a condition and a computed name as it reads them
-- ('assertion', 'selection'), before 'Nix.Expr.Resolve.resolveVars'
-- rewrites the tree.  A tree the resolver
-- has rewritten prints as near to that as it allows: a constant made of
-- @true@, @false@ or @null@ prints as that name, and a variable left to
-- a @with@ ('EWithVar') by its name.  A variable bound to a slot
-- ('EResolvedVar') has no name left, and prints as the slot, @(level,
-- index)@: a notation of this module's own, which nothing of upstream's
-- corresponds to.
module Nix.Expr.Show
  ( shownExpr,
    assertion,
    selection,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.List (intersperse, sortOn)
import Data.String (IsString (..))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Expr.ParsedString (ParsedString (..), indentedString, partPiece, quotedString)
import Nix.Expr.Print (formatXmlFloat, printIdentifier, quotedBytes)
import Nix.Expr.Types

-- ---------------------------------------------------------------------------
-- Printing
-- ---------------------------------------------------------------------------

-- | What is printed of an expression: text, and the path literals in it,
-- each in its place.
newtype Printed = Printed ([Either Text BB.Builder] -> [Either Text BB.Builder])

instance Semigroup Printed where
  Printed first <> Printed second = Printed (first . second)

instance Monoid Printed where
  mempty = Printed id

-- | The punctuation and keywords the printer writes, all of them ASCII.
instance IsString Printed where
  fromString = text . BB.string7

text :: BB.Builder -> Printed
text builder = Printed (Right builder :)

pathLiteral :: Text -> Printed
pathLiteral path = Printed (Left path :)

-- | Parts printed before, each in its place.
stored :: [ShownPart] -> Printed
stored = foldMap $ \case
  ShownText bytes -> text (BB.byteString bytes)
  ShownPath path -> pathLiteral path

-- | The assert of a condition and a body, @assert c; b@, which holds the
-- condition as it prints ('shownExpr').  The parser makes every assert
-- with it, of the condition as it read it.
assertion :: Expr -> Expr -> Expr
assertion condition = EAssert (shownExpr condition) condition

-- | The select of an attribute path from a subject, @s.path@ or @s.path
-- or d@, each name the path computes held with the name as it prints
-- ('shownExpr').  The parser makes every select with it, of the names as
-- it read them.
selection :: Expr -> AttrPath -> Maybe Expr -> Expr
selection subject path = ESelect subject (map segment path)
  where
    segment (StaticKey name) = StaticSegment name
    segment (DynamicKey name) = DynamicSegment (shownExpr name) name

-- | An expression as upstream's @Expr::show@ prints it.  A path literal
-- prints as the path its value holds, which depends on where the
-- expression is evaluated, so one is handed back as written
-- ('ShownPath'), between the runs of text around it.
shownExpr :: Expr -> [ShownPart]
shownExpr expr = parts mempty (pieces [])
  where
    Printed pieces = printed expr
    parts run = \case
      [] -> flush run []
      Right more : rest -> parts (run <> more) rest
      Left path : rest -> flush run (ShownPath path : parts mempty rest)
    flush run following
      | BS.null bytes = following
      | otherwise = ShownText bytes : following
      where
        bytes = BL.toStrict (BB.toLazyByteString run)

printed :: Expr -> Printed
printed expr = case expr of
  ELit atom -> atomOf atom
  EStr parts -> string (quotedString parts)
  EIndStr parts -> string (indentedString parts)
  -- Upstream concatenates the path of the head piece with the pieces
  -- after it, a string for each token of the text among them (the
  -- @path_start@ and @string_parts_interpolated@ rules of parser.y).
  EPathStr headPiece parts -> concatenation (pathHead headPiece : map (piece . partPiece) parts)
  EVar _ name -> identifier name
  EWithVar name -> identifier name
  EResolvedVar level index -> text ("(" <> BB.intDec level <> ", " <> BB.intDec index <> ")")
  EPos _ -> "__curPos"
  EAttrs recursive bindings _ -> (if recursive then "rec " else mempty) <> "{ " <> bindingsOf bindings <> "}"
  EList elements -> "[ " <> foldMap (\element -> "(" <> printed element <> ") ") elements <> "]"
  ESelect subject path fallback ->
    "(" <> printed subject <> ")." <> selectionPathOf path <> foldMap (\value -> " or (" <> printed value <> ")") fallback
  EHasAttr subject path -> "((" <> printed subject <> ") ? " <> attrPathOf path <> ")"
  EApp {} -> call
  ELambda _ formals body _ -> "(" <> formalsOf formals <> ": " <> printed body <> ")"
  ELet bindings body _ -> "(let " <> bindingsOf bindings <> "in " <> printed body <> ")"
  EIf condition whenTrue whenFalse ->
    "(if " <> printed condition <> " then " <> printed whenTrue <> " else " <> printed whenFalse <> ")"
  EWith scope body -> "(with " <> printed scope <> "; " <> printed body <> ")"
  -- The condition as it was printed when the assert was made.
  EAssert shown _ body -> "assert " <> stored shown <> "; " <> printed body
  EUnary OpNot operand -> negation (printed operand)
  EUnary OpNegate _ -> call
  EBinary op left right -> case op of
    OpEq -> infixed "=="
    OpNeq -> infixed "!="
    OpAnd -> infixed "&&"
    OpOr -> infixed "||"
    OpImpl -> infixed "->"
    OpUpdate -> infixed "//"
    OpConcat -> infixed "++"
    -- An @ExprConcatStrings@ of the two operands.
    OpAdd -> infixed "+"
    OpSub -> call
    OpMul -> call
    OpDiv -> call
    OpLt -> call
    OpGt -> call
    -- Upstream's parser reads each as the negation of the opposite
    -- comparison, a call of @__lessThan@ (the @expr_op@ rules of
    -- parser.y).
    OpLte -> negation (callOf (lessThan right left))
    OpGte -> negation (callOf (lessThan left right))
    where
      infixed symbol = "(" <> printed left <> " " <> symbol <> " " <> printed right <> ")"
  where
    string (PlainString bytes) = quoted bytes
    string (ConcatenatedString pieces) = concatenation (map piece pieces)
    piece = either quoted printed
    call = callOf (called expr)
    negation operand = "(! " <> operand <> ")"

-- | A call's function and its arguments, the last first.
type Call = (Printed, [Printed])

callOf :: Call -> Printed
callOf (function, arguments) = "(" <> function <> foldMap (" " <>) (reverse arguments) <> ")"

lessThan :: Expr -> Expr -> Call
lessThan left right = ("__lessThan", [printed right, printed left])

-- | The call upstream's parser builds of an expression (an @ExprCall@,
-- in the @expr_app@ and @expr_op@ rules of parser.y): an application
-- adds its argument to the call in function position, however that call
-- was written, so @(a - b) c@ is one call of @__sub@ with three
-- arguments; the arithmetic operators other than @+@ and the two strict
-- comparisons are calls of the primops they name, and a negation
-- subtracts from 0.  Any other expression is called with no argument
-- yet.
--
-- A call with the variable @or@ ('orName') is the exception: upstream
-- builds a new call around the expression before the @or@, whatever that
-- is, so @(f a) or@ is a call of a call, @((f a) or)@, and an argument
-- after the @or@ joins that outer call, @(f a) or b@ being @((f a) or b)@.
called :: Expr -> Call
called = \case
  EApp function argument@(EVar _ name)
    | name == orName -> (printed function, [printed argument])
  EApp function argument -> (printed argument :) <$> called function
  EUnary OpNegate operand -> ("__sub", [printed operand, "0"])
  EBinary OpSub left right -> ("__sub", [printed right, printed left])
  EBinary OpMul left right -> ("__mul", [printed right, printed left])
  EBinary OpDiv left right -> ("__div", [printed right, printed left])
  EBinary OpLt left right -> lessThan left right
  EBinary OpGt left right -> lessThan right left
  function -> (printed function, [])

-- | The head piece of an interpolated path.  Upstream's parser makes a
-- path of the piece, which ends in no slash, and puts back the slash of
-- a piece written with more than one character that ends in one (the
-- @path_start@ rule of parser.y).  So the slash is text after the path,
-- decided by the piece as written: the one character of the root, @\/@,
-- gains none, whatever path a host makes of it.
pathHead :: Text -> Printed
pathHead piece
  | T.length piece > 1, "/" `T.isSuffixOf` piece = pathLiteral piece <> "/"
  | otherwise = pathLiteral piece

atomOf :: NixAtom -> Printed
atomOf = \case
  NixInt n -> text (BB.int64Dec n)
  NixFloat d -> text (TE.encodeUtf8Builder (formatXmlFloat d))
  -- The constants the resolver makes of the variables of these names.
  NixBool True -> "true"
  NixBool False -> "false"
  NixNull -> "null"
  NixUri uri -> quoted (TE.encodeUtf8 uri)
  NixPath path -> pathLiteral path

-- | A string literal, upstream's @printLiteralString@.
quoted :: ByteString -> Printed
quoted bytes = text (quotedBytes (BS.length bytes) bytes)

-- | A name as upstream writes a symbol (@printIdentifier@): a variable's,
-- an attribute's or a formal's.
identifier :: Text -> Printed
identifier = text . printIdentifier . TE.encodeUtf8

-- | Upstream's @ExprConcatStrings::show@: the pieces joined by @+@.
concatenation :: [Printed] -> Printed
concatenation pieces = "(" <> mconcat (intersperse " + " pieces) <> ")"

-- | Upstream's @showAttrSelectionPath@.
attrPathOf :: AttrPath -> Printed
attrPathOf = mconcat . intersperse "." . map key
  where
    key (StaticKey name) = identifier name
    key (DynamicKey name) = dynamicName name

-- | A select's path as 'attrPathOf' prints a path, a computed name by its
-- expression.
selectionPathOf :: [SelectSegment] -> Printed
selectionPathOf = mconcat . intersperse "." . map segment
  where
    segment (StaticSegment name) = identifier name
    segment (DynamicSegment _ name) = dynamicName name

dynamicName :: Expr -> Printed
dynamicName name = "\"${" <> printed name <> "}\""

-- | Upstream's @ExprAttrs::showBindings@: the names inherited from the
-- scope, then each @inherit (from)@ in the order written, then the other
-- static attributes, each group in the order of its names' bytes, and
-- last the dynamic attributes as written.
bindingsOf :: [Binding] -> Printed
bindingsOf bindings = inherited <> foldMap inheritedFrom bindings <> foldMap static (byName fst statics) <> foldMap dynamic bindings
  where
    inherited = inheritOf mempty [name | Inherit _ name _ <- bindings]
    inheritedFrom = \case
      InheritFrom from names -> inheritOf (" (" <> printed from <> ")") [name | InheritedName _ name <- names]
      _ -> mempty
    inheritOf _ [] = mempty
    inheritOf from names = "inherit" <> from <> foldMap (\name -> " " <> identifier name) (byName id names) <> "; "
    statics = [(name, value) | NamedBinding _ (StaticKey name) value <- bindings]
    static (name, value) = identifier name <> " = " <> printed value <> "; "
    dynamic = \case
      NamedBinding _ (DynamicKey name) value -> dynamicName name <> " = " <> printed value <> "; "
      _ -> mempty

-- | In the order of the names' bytes, as upstream compares two symbols'
-- strings.
byName :: (a -> Text) -> [a] -> [a]
byName name = sortOn (TE.encodeUtf8 . name)

-- | Upstream's @ExprLambda::show@ up to the colon: a set pattern's
-- formals in the order of their names, then the name the whole argument
-- is bound to.
formalsOf :: Formals -> Printed
formalsOf = \case
  FormalName name -> identifier name
  FormalSet formals ellipsis -> setPattern formals ellipsis
  FormalNamedSet name formals ellipsis -> setPattern formals ellipsis <> " @ " <> identifier name
  where
    setPattern formals ellipsis =
      "{ " <> mconcat (intersperse ", " (map formal (byName fName formals) <> ["..." | ellipsis])) <> " }"
    formal (Formal _ name fallback) = identifier name <> foldMap (\value -> " ? " <> printed value) fallback
