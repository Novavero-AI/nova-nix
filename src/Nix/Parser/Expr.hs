-- | Recursive descent expression parser for the Nix language.
--
-- Precedence levels, lowest (top) to highest (deepest), as upstream
-- Nix's grammar declares them:
--
-- > lambda, let, with, assert, if
-- > ->
-- > ||
-- > &&
-- > == !=
-- > < > <= >=
-- > //
-- > !
-- > + -
-- > * /
-- > ++
-- > ?
-- > negate
-- > application
-- > selection
--
-- The infix operators are read by precedence climbing ('parseBounded'),
-- and a prefix operator's operand runs as far as the operators tighter
-- than it, as upstream Nix's parser reads one: @-x ? a@ is @(-x) ? a@,
-- and @a + !b + c@ is @a + !(b + c)@.
-- Entirely pure. No IO, no Megaparsec, no Parsec.
--
-- The parser notes each name ('recordName') where upstream's parser
-- interns one, in the order it does.  Bison runs a rule's action once
-- the rule's whole right-hand side is parsed, so a name a rule's own
-- action interns comes after the names inside it: a function's argument
-- after its body, a formal after its default.  Upstream's GLR parser
-- defers the actions of a split stack and runs them in that same order
-- once one reading survives (glr.c in bison 3.8), so a split never
-- changes the order.  A reading this parser backtracks out of drops its
-- names with it.
--
-- It raises a warning ('warn') where the action of upstream's rule
-- prints one, so the warnings of a source come in upstream's order too.
module Nix.Parser.Expr
  ( -- * Entry point
    parseTopLevel,

    -- * Expression parsers (exported for testing)
    parseExpr,
  )
where

import Control.Monad (foldM, when)
import Data.ByteString (ByteString)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Expr.ParsedString (plainStringBytes)
import Nix.Expr.Print (printSrcPos, printSymbol)
import Nix.Expr.Show (assertion, selection)
import Nix.Expr.Types
import Nix.Parser.Internal (Parser (..), SymbolPlace, advance, atEnd, currentPos, deeperError, expect, expectIdent, failAs, failWithError, match, parseError, peek, peekMaybe, peekSecond, recordName, showToken, sourceBetween, symbolPlace, tryParserKeepError, warn)
import Nix.Parser.Lexer (Token (..))
import Nix.Parser.ParseError (ParseError (..))
import Nix.Parser.ParseWarning (ParseWarning (..))

-- ---------------------------------------------------------------------------
-- Top level
-- ---------------------------------------------------------------------------

-- | Parse a complete Nix file (one expression, then EOF).
parseTopLevel :: Parser Expr
parseTopLevel = do
  expr <- parseExpr
  done <- atEnd
  if done
    then pure expr
    else do
      tok <- peek
      parseError ("unexpected " <> showToken tok <> " after expression")

-- ---------------------------------------------------------------------------
-- Expression (entry point for precedence climbing)
-- ---------------------------------------------------------------------------

-- | Parse a whole expression, upstream's @expr@: a function, a
-- @let ... in@, a @with@, an @assert@ or an @if@ (@expr_function@ and
-- @expr_if@ in parser.y), or an operator expression.  Only here are those
-- four read, so none of them is an operand, an argument or an element of a
-- list, and what follows the body of one, an @or@ among it, is read by
-- what encloses it.  A brace after @let@ opens the legacy @let { ... }@,
-- a simple expression ('parseAtom') that operators may follow.
parseExpr :: Parser Expr
parseExpr = do
  tok <- peek
  case tok of
    TokLBrace -> parseLambdaOrAttrSet
    TokIdent _ -> parseLambdaOrIdent
    TokLet -> do
      next <- peekSecond
      case next of
        Just TokLBrace -> parseOperators
        _ -> parseLet
    TokIf -> parseIf
    TokWith -> parseWith
    TokAssert -> parseAssert
    _ -> parseOperators

-- ---------------------------------------------------------------------------
-- Lambda detection
-- ---------------------------------------------------------------------------

-- | Identifier at start: could be @x: body@ or @name\@{...}: body@ or just expr.
-- A lambda header (@ident :@, or @ident \@@) is grammatically
-- unambiguous: an identifier expression is never followed by @\@@, so
-- once the colon or the @\@@ is read we are committed, and a failure in
-- what follows (the rest of the header, or the body) propagates from where
-- it happened; it must not backtrack into the expression reading, whose
-- partial success would otherwise leave the outer parser complaining at the
-- stray colon or @\@@.
-- When no reading parses, the deepest failure is the one reported.
parseLambdaOrIdent :: Parser Expr
parseLambdaOrIdent = do
  simple <- tryParserKeepError trySimpleLambdaHeader
  case simple of
    Right body -> body
    Left simpleErr -> do
      named <- tryParserKeepError tryNamedSetLambdaHeader
      case named of
        Right body -> body
        Left namedErr -> do
          plain <- tryParserKeepError parseOperators
          case plain of
            Right e -> pure e
            Left plainErr ->
              failAs (deeperError simpleErr (deeperError namedErr plainErr))

-- | The header of @x: body@; on success, returns the committed body parse.
-- The argument's name is noted after the body's names, as upstream's
-- rule interns it (@expr_function@ in parser.y).
trySimpleLambdaHeader :: Parser (Parser Expr)
trySimpleLambdaHeader = do
  lambdaPos <- currentPos
  name <- expectIdent
  expect TokColon
  pure ((\body -> ELambda lambdaPos (FormalName name) body NoCaptureInfo) <$> parseExpr <* recordName name)

-- | The start of @name\@{ formals }: body@, up to and including the @\@@;
-- on success, returns the committed rest ('namedBeforeSet').
tryNamedSetLambdaHeader :: Parser (Parser Expr)
tryNamedSetLambdaHeader = do
  lambdaPos <- currentPos
  name <- expectIdent
  expect TokAt
  pure (namedBeforeSet lambdaPos name)

-- | Brace at start: could be @{ formals }: body@, @{ formals }\@name: body@, or attr set.
-- Same commitment rule as 'parseLambdaOrIdent': @... } :@ and
-- @... } \@@ never follow an attr set, so once the colon or the @\@@
-- after the formals is read the lambda is committed to, and a failure
-- after it is reported from its own position (so a real error at line 410
-- of a formals-lambda file is not reported as an attr-set complaint at
-- line 2).  When both readings fail, the deeper failure wins, so a
-- malformed formal beats the attr-set branch's earlier stumble over the
-- first comma.
parseLambdaOrAttrSet :: Parser Expr
parseLambdaOrAttrSet = do
  headed <- tryParserKeepError trySetLambdaHeader
  case headed of
    Right body -> body
    Left lambdaErr -> do
      alt <- tryParserKeepError parseOperators
      case alt of
        Right e -> pure e
        Left attrErr -> failAs (deeperError lambdaErr attrErr)

-- | The start of @{ a, b ? default, ... }: body@ or
-- @{ a, b }\@name: body@, up to and including the colon or the @\@@; on
-- success, returns the committed rest ('setLambda', 'namedAfterSet').
trySetLambdaHeader :: Parser (Parser Expr)
trySetLambdaHeader = do
  lambdaPos <- currentPos
  expect TokLBrace
  (formals, hasEllipsis) <- parseFormalsBody
  -- Check for @name after the closing brace
  tok <- peek
  case tok of
    TokColon -> do
      _ <- advance
      pure (setLambda lambdaPos formals hasEllipsis)
    TokAt -> do
      _ <- advance
      pure (namedAfterSet lambdaPos formals hasEllipsis)
    _ -> parseError ("expected ':' or '@' after formals, got " <> showToken tok)

-- | The function @{ formals }: body@ written at the position given, which
-- is that of its first token: its body is parsed, then its formals are
-- checked ('validateFormals').
setLambda :: SrcPos -> [Formal] -> Bool -> Parser Expr
setLambda lambdaPos formals hasEllipsis = do
  body <- parseExpr
  validateFormals formals Nothing
  pure (ELambda lambdaPos (FormalSet formals hasEllipsis) body NoCaptureInfo)

-- | What follows the @\@@ of @{ formals }\@name: body@: the name, the
-- colon and the body.
namedAfterSet :: SrcPos -> [Formal] -> Bool -> Parser Expr
namedAfterSet lambdaPos formals hasEllipsis = do
  name <- expectIdent
  expect TokColon
  namedSetLambda lambdaPos name formals hasEllipsis

-- | What follows the @\@@ of @name\@{ formals }: body@: the formals, the
-- colon and the body.
namedBeforeSet :: SrcPos -> Text -> Parser Expr
namedBeforeSet lambdaPos name = do
  expect TokLBrace
  (formals, hasEllipsis) <- parseFormalsBody
  expect TokColon
  namedSetLambda lambdaPos name formals hasEllipsis

-- | The function @{ formals }\@name: body@ or @name\@{ formals }: body@
-- written at the position given, which is that of its first token: its
-- body is parsed, then its formals and its name are checked
-- ('validateFormals').  The name is noted after the formals' and the
-- body's names, which is when upstream Nix interns it.
namedSetLambda :: SrcPos -> Text -> [Formal] -> Bool -> Parser Expr
namedSetLambda lambdaPos name formals hasEllipsis = do
  body <- parseExpr
  recordName name
  validateFormals formals (Just (lambdaPos, name))
  pure (ELambda lambdaPos (FormalNamedSet name formals hasEllipsis) body NoCaptureInfo)

-- | Parse the inside of @{ ... }@ formals (comma-separated, optional defaults,
-- optional ellipsis). Expects the closing @}@.  A name written twice is
-- refused by the lambda once its body has parsed ('validateFormals').
parseFormalsBody :: Parser ([Formal], Bool)
parseFormalsBody = do
  tok <- peek
  case tok of
    TokRBrace -> do
      _ <- advance
      pure ([], False)
    TokEllipsis -> do
      _ <- advance
      expect TokRBrace
      pure ([], True)
    _ -> parseFormalsList []

parseFormalsList :: [Formal] -> Parser ([Formal], Bool)
parseFormalsList acc = do
  pos <- currentPos
  name <- expectIdent
  -- Check for default value
  hasDefault <- match TokQuestion
  defVal <-
    if hasDefault
      then Just <$> parseExpr
      else pure Nothing
  -- Upstream Nix interns a formal's name once the formal, its default
  -- included, is parsed.
  recordName name
  let formal = Formal {fPos = pos, fName = name, fDefault = defVal}
      newAcc = formal : acc
  tok <- peek
  case tok of
    TokComma -> do
      _ <- advance
      -- Check for ellipsis after comma
      next <- peek
      case next of
        TokEllipsis -> do
          _ <- advance
          expect TokRBrace
          pure (reverse newAcc, True)
        TokRBrace -> do
          _ <- advance
          pure (reverse newAcc, False)
        _ -> parseFormalsList newAcc
    TokRBrace -> do
      _ <- advance
      pure (reverse newAcc, False)
    _ -> parseError ("expected ',' or '}' in formals, got " <> showToken tok)

-- | How often a formal's name is written: once, or again, at the position
-- of its second formal.
data Written = WrittenOnce | WrittenAgain !SrcPos

-- | Refuse a lambda's formals once its body has parsed, as upstream Nix
-- does, so a syntax error in the body is the one reported.  Of the names
-- written twice, the one refused is the name whose symbol stands first
-- ('SymbolPlace'), at its second formal, since upstream orders the
-- formals by symbol before it looks; then an \@-name that one of the
-- formals has, at the lambda.
validateFormals :: [Formal] -> Maybe (SrcPos, Text) -> Parser ()
validateFormals formals named = do
  place <- symbolPlace
  let written = foldl' write Map.empty formals
      write seen formal = Map.alter (Just . again (fPos formal)) (fName formal) seen
      again _ Nothing = WrittenOnce
      again pos (Just WrittenOnce) = WrittenAgain pos
      again _ (Just earlier) = earlier
      firstByPlace found name (WrittenAgain pos) = case found of
        Just (earlier, _) | place earlier < place name -> found
        _ -> Just (name, pos)
      firstByPlace found _ WrittenOnce = found
  case Map.foldlWithKey' firstByPlace Nothing written of
    Just (name, pos) -> failAt pos (duplicateFormal name)
    Nothing -> case named of
      Just (lambdaPos, name) | Map.member name written -> failAt lambdaPos (duplicateFormal name)
      _ -> pure ()
  where
    duplicateFormal name = "duplicate formal function argument '" <> name <> "'"

-- ---------------------------------------------------------------------------
-- Operators
-- ---------------------------------------------------------------------------

-- | How tightly an operator binds, loosest first: the precedence each
-- operator of upstream Nix's grammar declares.
data Level
  = LevelImplication
  | LevelOr
  | LevelAnd
  | LevelEquality
  | LevelComparison
  | LevelUpdate
  | LevelNot
  | LevelAddition
  | LevelMultiplication
  | LevelConcat
  | LevelHasAttr
  | LevelNegate
  deriving (Eq, Ord)

-- | How an infix operator meets another of its own level: grouped to the
-- left, grouped to the right, or refused.
data Grouping = GroupsLeft | GroupsRight | GroupsNone

-- | What an infix operator builds from its left operand and what follows.
data Operation
  = -- | A binary operator over two expressions.
    Binary !BinaryOp
  | -- | @?@, whose right operand is an attribute path.  Nothing can follow
    -- an attribute path inside it, so a @?@ after one applies to the
    -- whole, as it does upstream, where the grammar's no-chaining rule for
    -- @?@ never meets a second one: @a ? b ? c@ is @(a ? b) ? c@.
    HasAttr

-- | An infix operator: its level, grouping and operation.
data Infix = Infix !Level !Grouping !Operation

-- | The infix operator a token is, if it is one.
infixOperator :: Token -> Maybe Infix
infixOperator tok = case tok of
  TokImpl -> Just (Infix LevelImplication GroupsRight (Binary OpImpl))
  TokOr -> Just (Infix LevelOr GroupsLeft (Binary OpOr))
  TokAnd -> Just (Infix LevelAnd GroupsLeft (Binary OpAnd))
  TokEq -> Just (Infix LevelEquality GroupsNone (Binary OpEq))
  TokNeq -> Just (Infix LevelEquality GroupsNone (Binary OpNeq))
  TokLt -> Just (Infix LevelComparison GroupsNone (Binary OpLt))
  TokGt -> Just (Infix LevelComparison GroupsNone (Binary OpGt))
  TokLte -> Just (Infix LevelComparison GroupsNone (Binary OpLte))
  TokGte -> Just (Infix LevelComparison GroupsNone (Binary OpGte))
  TokUpdate -> Just (Infix LevelUpdate GroupsRight (Binary OpUpdate))
  TokPlus -> Just (Infix LevelAddition GroupsLeft (Binary OpAdd))
  TokMinus -> Just (Infix LevelAddition GroupsLeft (Binary OpSub))
  TokStar -> Just (Infix LevelMultiplication GroupsLeft (Binary OpMul))
  TokSlash -> Just (Infix LevelMultiplication GroupsLeft (Binary OpDiv))
  TokConcat -> Just (Infix LevelConcat GroupsRight (Binary OpConcat))
  TokQuestion -> Just (Infix LevelHasAttr GroupsLeft HasAttr)
  _ -> Nothing

-- | Which levels an operator expression takes in.
data Bound
  = -- | This level and every tighter one.
    AtLeast !Level
  | -- | Only the levels tighter than this one.
    Tighter !Level

-- | Whether a bound takes in an operator of a level.
admits :: Bound -> Level -> Bool
admits (AtLeast lowest) level = level >= lowest
admits (Tighter lowest) level = level > lowest

-- | An operator expression: an operand and every infix operator after it.
parseOperators :: Parser Expr
parseOperators = parseBounded (AtLeast LevelImplication)

-- | An operand and the infix operators the bound takes in after it, as
-- upstream's grammar resolves its precedences.  A prefix operator's
-- operand runs to the end of the tighter operators after it, so
-- @!a + b@ is @!(a + b)@, @1 + !a + b@ is @1 + !(a + b)@ and @-a ? b@ is
-- @(-a) ? b@.  Two operators of a level that groups neither way, such as
-- @a == b == c@ or @a \< b \> c@, are refused at the second.
parseBounded :: Bound -> Parser Expr
parseBounded bound = parseOperand >>= extend
  where
    extend lhs = do
      next <- peekMaybe
      case next >>= infixOperator of
        Just (Infix level grouping operation)
          | admits bound level -> do
              _ <- advance
              combined <- case operation of
                Binary op -> EBinary op lhs <$> parseBounded (rightBound grouping level)
                HasAttr -> EHasAttr lhs <$> parseAttrPath
              refuseRepeat grouping level
              extend combined
        _ -> pure lhs

-- | The bound of an infix operator's right operand.
rightBound :: Grouping -> Level -> Bound
rightBound grouping level = case grouping of
  GroupsRight -> AtLeast level
  GroupsLeft -> Tighter level
  GroupsNone -> Tighter level

-- | Refuse an operator of the level just parsed when that level groups
-- neither way.
refuseRepeat :: Grouping -> Level -> Parser ()
refuseRepeat grouping level = case grouping of
  GroupsNone -> do
    next <- peekMaybe
    case next of
      Just tok
        | Just (Infix nextLevel _ _) <- infixOperator tok,
          nextLevel == level ->
            parseError ("unexpected " <> showToken tok <> ": the operator does not chain")
      _ -> pure ()
  GroupsLeft -> pure ()
  GroupsRight -> pure ()

-- | An operand: a prefix operator and its operand, or an application.
-- @!@'s operand takes in the operators tighter than it, and @-@'s none.
parseOperand :: Parser Expr
parseOperand = do
  tok <- peek
  case tok of
    TokNot -> advance *> (EUnary OpNot <$> parseBounded (Tighter LevelNot))
    TokMinus -> advance *> (EUnary OpNegate <$> parseBounded (Tighter LevelNegate))
    _ -> parseApp

-- | Function application (juxtaposition, left-associative): upstream's
-- @expr_app@.  A call with @or@ in function position is the application
-- either reading of @or@ makes, @f or x@ being @(f or) x@ both ways, so
-- it warns of nothing; one that is an argument warns
-- ('parseSelectWarned').
parseApp :: Parser Expr
parseApp = do
  func <- selectedExpr <$> parseSelect
  loopApp func
  where
    loopApp func = do
      tok <- peekMaybe
      case tok of
        Just t | canStartAtom t -> do
          arg <- parseSelectWarned
          loopApp (EApp func arg)
        _ -> pure func

-- | What upstream's @expr_select@ reads (parser.y at 2.36.0).
data Selected
  = -- | A simple expression, or a select from one.
    Selected !Expr
  | -- | A simple expression called with the variable @or@ (the
    -- @expr_simple OR_KW@ rule): where the expression starts, where its
    -- @or@ ends, and the call.
    CalledWithOr !SrcPos !SrcPos !Expr

-- | The expression an @expr_select@ is, whichever rule read it.
selectedExpr :: Selected -> Expr
selectedExpr (Selected expr) = expr
selectedExpr (CalledWithOr _ _ call) = call

-- | Upstream's @expr_select@: a simple expression alone, one an attribute
-- path is selected from (@e.a@, @e.a or default@), or one called with the
-- variable @or@ (@e or@).  The rule reads one of the three and no more:
-- nothing selects from a select or from a call with @or@, and no @or@
-- follows either but the one before a default.
--
-- An @or@ after an attribute path commits to a default, as upstream's LR
-- grammar does, so a default that fails to parse reports its own error.
-- The default is an @expr_select@ itself.
--
-- The variable of a call with @or@ is at the position the simple
-- expression starts, the rule's own (@CUR_POS@), which is where an
-- undefined @or@ is reported.  Its name is a symbol upstream interns as
-- its evaluator starts ("Nix.Eval.StartupSymbols"), so it is not noted
-- for the interning order.
parseSelect :: Parser Selected
parseSelect = do
  start <- currentPos
  subject <- parseAtom
  next <- peekMaybe
  case next of
    Just TokDot -> do
      _ <- advance
      path <- parseAttrPath
      Selected . selection subject path <$> parseDefault
    Just TokOrKw -> do
      SrcPos origin line column <- currentPos
      _ <- advance
      let end = SrcPos origin line (column + T.length orName)
      pure (CalledWithOr start end (EApp subject (EVar (Just start) orName)))
    _ -> pure (Selected subject)

-- | The default of a select, if an @or@ follows its attribute path.
parseDefault :: Parser (Maybe Expr)
parseDefault = do
  next <- peekMaybe
  case next of
    Just TokOrKw -> advance *> (Just <$> parseSelectWarned)
    _ -> pure Nothing

-- | An @expr_select@ where upstream's grammar warns of a call with @or@
-- ('OrAsIdentifier'): an argument (the @expr_app@ rule), an element of a
-- list (@list@) or the default of a select (@expr_select@).  The rule's
-- action warns, so the warning comes after any raised inside the call.
parseSelectWarned :: Parser Expr
parseSelectWarned = do
  selected <- parseSelect
  case selected of
    Selected expr -> pure expr
    CalledWithOr start end call -> do
      written <- sourceBetween start end
      call <$ warn (OrAsIdentifier start written)

-- ---------------------------------------------------------------------------
-- Atoms
-- ---------------------------------------------------------------------------

-- | A simple expression, upstream's @expr_simple@ (parser.y).  The only
-- one that starts with @let@ is the legacy @let { ... }@, so a
-- @let ... in@ here is refused at the token after the keyword, where
-- upstream's grammar refuses it, and an @if@, a @with@ or an @assert@
-- where it stands: 'parseExpr' reads those four.
parseAtom :: Parser Expr
parseAtom = do
  tok <- peek
  case tok of
    TokInt n -> advance >> pure (ELit (NixInt n))
    TokFloat d -> advance >> pure (ELit (NixFloat d))
    TokUri u -> advance >> pure (ELit (NixUri u))
    TokPath p -> advance >> pure (ELit (NixPath p))
    TokPathInterpStart headPiece -> advance >> EPathStr headPiece <$> parsePathParts
    TokSearchPath name -> advance >> pure (searchPathCall name)
    TokIdent name
      | name == curPosIdentifier -> EPos <$> currentPos <* advance
      -- Upstream interns a variable's name where it reads it
      -- (expr_simple in parser.y), however the variable is later bound.
      | otherwise -> EVar . Just <$> currentPos <*> (name <$ advance) <* recordName name
    TokStringOpen -> parseString
    TokIndStringOpen -> parseIndString
    TokLParen -> parseParen
    TokLBracket -> parseList
    TokLBrace -> do
      _ <- advance
      parseAttrSet False
    TokRec -> do
      _ <- advance
      expect TokLBrace
      parseAttrSet True
    TokLet -> do
      _ <- advance
      expect TokLBrace
      legacyLet
    _ -> parseError ("unexpected " <> showToken tok)

-- | The identifier upstream's parser reads as the position it is written
-- at rather than as a variable, wherever it is an expression (the @ID@
-- rule of @expr_simple@, parser.y at 2.24.9).  Only that rule checks the
-- name: an @inherit@ copies a variable of any name, @__curPos@ included.
curPosIdentifier :: Text
curPosIdentifier = "__curPos"

-- | The call a search path @\<name\>@ parses as, @__findFile __nixPath
-- "name"@, as upstream's parser makes it (the @SPATH@ rule of
-- @expr_simple@, parser.y at 2.24.9).  Both are variables, so a binding
-- of either in scope is the one the call uses.  Upstream interns both
-- names as its evaluator starts ("Nix.Eval.StartupSymbols"), so the
-- parser notes neither for the interning order.  Upstream makes both
-- variables from their symbols alone, with no position.
searchPathCall :: Text -> Expr
searchPathCall name =
  EApp (EApp (EVar Nothing findFileVariable) (EVar Nothing nixPathVariable)) (EStr [StrLit (TE.encodeUtf8 name)])

-- | The variables a search path's call names: upstream's @findFile@ and
-- @nixPath@ symbols.
findFileVariable, nixPathVariable :: Text
findFileVariable = "__findFile"
nixPathVariable = "__nixPath"

-- ---------------------------------------------------------------------------
-- Strings
-- ---------------------------------------------------------------------------

parseString :: Parser Expr
parseString = do
  expect TokStringOpen
  parts <- parseStringParts TokStringClose
  pure (EStr parts)

parseIndString :: Parser Expr
parseIndString = do
  expect TokIndStringOpen
  parts <- parseStringParts TokIndStringClose
  pure (EIndStr parts)

parseStringParts :: Token -> Parser [StringPart]
parseStringParts closer = go []
  where
    go acc = do
      tok <- peek
      case tok of
        _ | tok == closer -> do
          _ <- advance
          pure (reverse acc)
        TokStringLit txt -> do
          _ <- advance
          go (StrLit txt : acc)
        TokStringEsc txt -> do
          _ <- advance
          go (StrEsc txt : acc)
        TokInterpOpen -> do
          _ <- advance
          expr <- parseExpr
          expect TokInterpClose
          go (StrInterp expr : acc)
        _ -> parseError ("unexpected " <> showToken tok <> " in string")

-- | The pieces of an interpolated path literal, after the opening head
-- piece: the tokens of its text and its interpolations until the
-- lexer's synthesized 'TokPathEnd', each token a part of its own, and
-- any number of tokens anywhere.  Upstream's grammar takes one token of
-- text at most before the first interpolation
-- (@string_parts_interpolated@ in parser.y), but it counts from where its
-- lexer starts a path, which is not always where this lexer starts one
-- (@x\/\/\/${a}@ is @x \/\/ \/a@ there), so no count is refused here.
-- The lexer emits nothing else between the opener and the end, so the
-- trailing case is a defect signal, not a user-facing grammar error.
parsePathParts :: Parser [StringPart]
parsePathParts = go []
  where
    go acc = do
      tok <- peek
      case tok of
        TokPathEnd -> do
          _ <- advance
          pure (reverse acc)
        TokPathLit txt -> do
          _ <- advance
          go (StrLit (TE.encodeUtf8 txt) : acc)
        TokInterpOpen -> do
          _ <- advance
          expr <- parseExpr
          expect TokInterpClose
          go (StrInterp expr : acc)
        _ -> parseError ("unexpected " <> showToken tok <> " in path")

-- ---------------------------------------------------------------------------
-- Compound expressions
-- ---------------------------------------------------------------------------

parseParen :: Parser Expr
parseParen = do
  expect TokLParen
  expr <- parseExpr
  expect TokRParen
  pure expr

parseList :: Parser Expr
parseList = do
  expect TokLBracket
  EList <$> parseListElems

parseListElems :: Parser [Expr]
parseListElems = go []
  where
    go acc = do
      tok <- peek
      case tok of
        TokRBracket -> do
          _ <- advance
          pure (reverse acc)
        _ | canStartAtom tok -> do
          elem_ <- parseSelectWarned
          go (elem_ : acc)
        _ -> parseError ("unexpected " <> showToken tok <> " in list")

parseAttrSet :: Bool -> Parser Expr
parseAttrSet isRec =
  (\bs -> EAttrs isRec bs NoCaptureInfo) <$> parseBindings

parseBindings :: Parser [Binding]
parseBindings = go noneDefined
  where
    go defined = do
      tok <- peek
      case tok of
        TokRBrace -> do
          _ <- advance
          pure (definedBindings defined)
        TokInherit -> parseInherit >>= foldM defineBinding defined >>= go
        _ -> parseNamedBinding >>= defineBinding defined >>= go

-- ---------------------------------------------------------------------------
-- Binding normalization (upstream parser.y addAttr semantics)
-- ---------------------------------------------------------------------------

-- | What a static name of a binding list is defined as, at the position
-- of its first definition:
--
-- * a value written for it, which a set literal written for the name
--   again merges into when the value is one too;
-- * a set literal another has been merged into, held as its bindings
--   defined so far and its @rec@ marker until the list closes, so each
--   merge adds only the new literal's names, as upstream's @addAttr@ adds
--   them to the set it already holds;
-- * an inherited name, which nothing merges into.
data NameDef
  = DefinedAs !SrcPos !Expr
  | DefinedMerged !SrcPos !Bool !Defined
  | DefinedInherited !SrcPos

-- | Where a name was defined.
defPos :: NameDef -> SrcPos
defPos (DefinedAs pos _) = pos
defPos (DefinedMerged pos _ _) = pos
defPos (DefinedInherited pos) = pos

-- | One name a binding defines, and what it is defined as.
data Definition = Definition !Text !NameDef

-- | A binding of a list as it was first defined: a static name with its
-- value, which a merge into it replaces in the list's names, or a binding
-- kept whole, an inherit clause or a binding of a dynamic name.
data Slot = StaticSlot !Text !SrcPos !Expr | WholeSlot !Binding

-- | The bindings of one list defined so far: how and where each name was
-- first defined, by name, and the bindings in the order they were first
-- defined, newest first.
data Defined = Defined !(Map Text NameDef) ![Slot]

-- | A list with nothing defined yet.
noneDefined :: Defined
noneDefined = Defined Map.empty []

-- | The normalized bindings, in the order they were first defined.  A set
-- literal is looked up in the names, where a merge into it left it
-- merged; any other value is the one first written.
definedBindings :: Defined -> [Binding]
definedBindings (Defined names slots) = map binding (reverse slots)
  where
    binding (WholeSlot whole) = whole
    binding (StaticSlot key pos value@(EAttrs {})) = NamedBinding pos (StaticKey key) (merged key value)
    binding (StaticSlot key pos value) = NamedBinding pos (StaticKey key) value
    merged key value = case Map.lookup key names of
      Just (DefinedMerged _ isRec defined) -> EAttrs isRec (definedBindings defined) NoCaptureInfo
      _ -> value

-- | Define a binding of the set or let being read, the way upstream's
-- parser (@addAttr@) does as each binding's rule reduces, so a duplicate
-- is refused before the parser reads anything after it, a nested
-- literal's included; the lexer runs ahead of it, so a lexical error
-- later in the source is reported first.  The binding is one
-- 'parseNamedBinding' has hoisted to one key, or one of an inherit
-- clause, its names defined in the order they are written
-- ('addBinding').
defineBinding :: Defined -> Binding -> Parser Defined
defineBinding defined binding = do
  place <- symbolPlace
  either (uncurry failAt) pure (addBinding place [] defined binding)

-- | Add a binding to the list at the given attribute path, its names
-- defined in the order they are written ('defineName').  The bindings
-- keep the order they are written in, a merged literal's as much as any
-- other's: what reads them after the parser, variable binding among it,
-- reads a merged set as it reads one written whole.
--
-- After normalization every static name appears exactly once, which also
-- makes the positional (slot-based) eval path applicable to sets and lets
-- that use nested attrpaths.
addBinding :: (Text -> SymbolPlace) -> [Text] -> Defined -> Binding -> Either (SrcPos, Text) Defined
addBinding place path (Defined names slots) binding = case binding of
  NamedBinding pos (StaticKey key) value
    | Map.member key names -> (`Defined` slots) <$> defineName place path names (Definition key (DefinedAs pos value))
    | otherwise -> Right (Defined (Map.insert key (DefinedAs pos value) names) (StaticSlot key pos value : slots))
  _ -> (`Defined` (WholeSlot binding : slots)) <$> foldM (defineName place path) names (definitions binding)

-- | The names a binding defines: none for a dynamic name, which the set
-- holds apart.
definitions :: Binding -> [Definition]
definitions (NamedBinding pos (StaticKey key) value) = [Definition key (DefinedAs pos value)]
definitions (NamedBinding {}) = []
definitions (Inherit pos name _) = [Definition name (DefinedInherited pos)]
definitions (InheritFrom _ inherited) = [Definition name (DefinedInherited pos) | InheritedName pos name <- inherited]

-- | Define one name of the list at the given attribute path, as
-- upstream's @addAttr@ (parser-state.hh) adds an attribute:
--
-- * a name not yet defined is added;
-- * a set literal written for a name a set literal already defines is
--   merged into it ('mergeInto'), so @a.b = 1; a.c = 2;@ and
--   @a = { b = 1; }; a.c = 2;@ both work.  A @rec@ marker on the
--   existing set governs the merged result; one on the new set is
--   discarded, exactly as upstream (its own comment documents the
--   discard).  The name keeps its first definition's position and each
--   merged binding its own, as upstream's do;
-- * any other duplicate definition is a parse error, as upstream
--   (@a = 1; a = 2;@, an @inherit@ name reused, merging into a
--   non-literal value), at the duplicate's position and naming the
--   attribute's whole path and where it was first defined, as upstream's
--   @dupAttr@.
defineName :: (Text -> SymbolPlace) -> [Text] -> Map Text NameDef -> Definition -> Either (SrcPos, Text) (Map Text NameDef)
defineName place path names (Definition key def) = case (Map.lookup key names, def) of
  (Nothing, _) -> Right (Map.insert key def names)
  (Just (DefinedAs firstPos (EAttrs isRec existing _)), DefinedAs _ (EAttrs _ new _)) -> do
    defined <- foldM (addBinding place (path ++ [key])) noneDefined existing
    merged firstPos isRec <$> mergeInto place (path ++ [key]) defined new
  (Just (DefinedMerged firstPos isRec defined), DefinedAs _ (EAttrs _ new _)) ->
    merged firstPos isRec <$> mergeInto place (path ++ [key]) defined new
  (Just first, _) ->
    Left (defPos def, "attribute '" <> T.intercalate "." (map printSymbol (path ++ [key])) <> "' already defined at " <> printSrcPos (defPos first))
  where
    merged firstPos isRec defined = Map.insert key (DefinedMerged firstPos isRec defined) names

-- | A set literal's bindings defined so far, at the given attribute path,
-- with those of another written for the same name merged in, as
-- upstream's @addAttr@ merges them: it adds the new literal's names one
-- at a time in its map's order, their symbols' ('SymbolPlace'), an
-- inherited name on its own as any other, so the first duplicate it
-- meets is the first of them in that order.  A static name the set did
-- not hold before takes a slot after the set's, in the order written.
mergeInto :: (Text -> SymbolPlace) -> [Text] -> Defined -> [Binding] -> Either (SrcPos, Text) Defined
mergeInto place path (Defined names slots) new = do
  merged <- foldM (defineName place path) names (sortOn (\(Definition name _) -> place name) (concatMap definitions new))
  pure (Defined merged (reverse (mapMaybe slot new) ++ slots))
  where
    slot (NamedBinding pos (StaticKey key) value)
      | Map.member key names = Nothing
      | otherwise = Just (StaticSlot key pos value)
    slot binding = Just (WholeSlot binding)

-- | @a.b.c = v;@ as one binding under its first key, the rest of the
-- path hoisted into nested set literals, one per level: @a = { b = { c =
-- v; }; };@, as upstream's @addAttr@ builds them, every level at the
-- path's position.
parseNamedBinding :: Parser Binding
parseNamedBinding = do
  pos <- currentPos
  firstKey <- parseAttrKey
  rest <- dottedKeys
  expect TokAssign
  val <- parseExpr
  expect TokSemicolon
  let nestUnder [] value = value
      nestUnder (key : keys) value = EAttrs False [NamedBinding pos key (nestUnder keys value)] NoCaptureInfo
  pure (NamedBinding pos firstKey (nestUnder rest val))

-- | An @inherit@ clause: one 'InheritFrom' for @inherit (from) x y;@, one
-- 'Inherit' per name for @inherit x y;@, each holding the variable it copies.
-- Each name is at its own position, as upstream's parser.y records them.
parseInherit :: Parser [Binding]
parseInherit = do
  expect TokInherit
  tok <- peek
  case tok of
    TokLParen -> do
      _ <- advance
      from <- parseExpr
      expect TokRParen
      names <- parseInheritNames
      expect TokSemicolon
      pure [InheritFrom from names]
    _ -> do
      names <- parseInheritNames
      expect TokSemicolon
      pure [Inherit pos name (EVar (Just pos) name) | InheritedName pos name <- names]

-- | The names of an @inherit@, each noted as upstream's parser interns it
-- (the @attrs@ rule of parser.y).
parseInheritNames :: Parser [InheritedName]
parseInheritNames = go []
  where
    go acc = do
      pos <- currentPos
      tok <- peek
      let inherited name = recordName name >> go (InheritedName pos name : acc)
      case tok of
        TokIdent name -> advance >> inherited name
        TokOrKw -> advance >> inherited orName
        _
          | startsStringAttr tok -> do
              key <- parseStringAttr
              case key of
                StaticKey name -> inherited name
                -- Upstream refuses the key once it is parsed, at its
                -- start (the attrs rule of parser.y).
                DynamicKey _ -> failAt pos "dynamic attributes not allowed in inherit"
        _ -> pure (reverse acc)

parseAttrPath :: Parser AttrPath
parseAttrPath = do
  first <- parseAttrKey
  rest <- dottedKeys
  pure (first : rest)

-- | The keys after an attribute path's first, each after a dot.  A dot
-- commits to the key after it, as upstream's LR grammar does (the
-- @attrpath@ rule, parser.y at 2.24.9), so a key that fails to parse
-- reports its own error, a string key that is not UTF-8 among them,
-- rather than backtracking to blame the dot.
dottedKeys :: Parser [AttrKey]
dottedKeys = go []
  where
    go acc = do
      dotted <- match TokDot
      if dotted
        then do
          key <- parseAttrKey
          go (key : acc)
        else pure (reverse acc)

-- | One key of an attribute path: an identifier or @or@ (upstream's
-- @attr@), or a string ('parseStringAttr').  A static one's name is noted
-- as upstream's parser interns it (the @attrpath@ rule of parser.y).
parseAttrKey :: Parser AttrKey
parseAttrKey = do
  tok <- peek
  key <- case tok of
    TokIdent name -> StaticKey name <$ advance
    TokOrKw -> StaticKey orName <$ advance
    _ -> parseStringAttr
  key <$ noteStatic key
  where
    noteStatic (StaticKey name) = recordName name
    noteStatic (DynamicKey _) = pure ()

-- | Whether a token opens a key written as a string or as @${ expr }@.
startsStringAttr :: Token -> Bool
startsStringAttr TokStringOpen = True
startsStringAttr TokInterpOpen = True
startsStringAttr _ = False

-- | A key written as a string or as @${ expr }@ (upstream's @string_attr@
-- in parser.y).  Upstream's @attrpath@ and @attrs@ rules make such a key a
-- name when its expression is an @ExprString@, and dynamic otherwise
-- (parser.y), so @let ${\"x\"} = 1; in x@ and @inherit ${\"x\"};@ are legal.
-- A double-quoted string with no interpolation is one, and so is a URI
-- (@string_parts@ and @expr_simple@ in parser.y), parentheses around either
-- included, since upstream's parser and this one both make a parenthesized
-- expression the expression itself (@expr_simple@ in parser.y).  An indented
-- string is one when @stripIndentation@ (parser-state.hh) leaves it no more
-- than a single piece that is one ('plainStringBytes').
parseStringAttr :: Parser AttrKey
parseStringAttr = do
  pos <- currentPos
  tok <- peek
  expr <- case tok of
    TokStringOpen -> parseString
    TokInterpOpen -> do
      _ <- advance
      inner <- parseExpr
      -- In expression context, the lexer doesn't track interpolation
      -- mode - } is TokRBrace rather than TokInterpClose.
      expect TokRBrace
      pure inner
    _ -> parseError ("expected attribute key, got " <> showToken tok)
  case plainStringBytes expr of
    Just bytes -> StaticKey <$> attrNameText pos bytes
    Nothing -> pure (DynamicKey expr)

-- | The name a string attribute key spells, the key starting at the
-- position given.  Attribute names are text here, so a key whose bytes are
-- not UTF-8 is a syntax error at the key, where upstream makes a symbol of
-- any bytes (the @attrpath@ and @attrs@ rules, parser.y at 2.24.9).
attrNameText :: SrcPos -> ByteString -> Parser Text
attrNameText pos bytes = case TE.decodeUtf8' bytes of
  Right name -> pure name
  Left _ -> failAt pos "attribute name is not valid UTF-8"

-- | Fail at a position the parser has already read past.
failAt :: SrcPos -> Text -> Parser a
failAt (SrcPos origin line col) message =
  failWithError
    ParseError
      { peFile = sourceName origin,
        peLine = line,
        peCol = col,
        peMessage = message
      }

-- | A @let ... in body@, which 'parseExpr' reads where no brace follows
-- the keyword: no binding starts with one.
--
-- A dynamic key at the top of a @let ... in@ is refused at the let once
-- the body has parsed, as upstream's rule refuses it (parser.y), so a
-- syntax error in the body is the one reported.  A dynamic key below the
-- top, @let a.${k} = 1;@, makes a nested set and is fine.
parseLet :: Parser Expr
parseLet = do
  letPos <- currentPos
  expect TokLet
  bindings <- parseLetBindings
  expect TokIn
  body <- parseExpr
  when (any isDynamic bindings) $
    failAt letPos "dynamic attributes not allowed in let"
  pure (ELet bindings body NoCaptureInfo)
  where
    isDynamic (NamedBinding _ (DynamicKey _) _) = True
    isDynamic _ = False

-- | The legacy @let { ...; body = e; }@, after its opening brace: the
-- select of 'legacyLetBody' from the recursive set of its bindings, as
-- upstream's parser makes it (the @LET '{' binds '}'@ rule of
-- @expr_simple@, parser.y at 2.36.0).  It is nothing more than that
-- select: the set takes a dynamic key as any set does, a key that
-- evaluates to @body@ among them, and one without the attribute fails
-- as a select of a missing attribute does.  Upstream selects by a symbol
-- it interns as its evaluator starts ("Nix.Eval.StartupSymbols"), so the
-- name is not noted for the interning order.
legacyLet :: Parser Expr
legacyLet = (\set -> selection set [StaticKey legacyLetBody] Nothing) <$> parseAttrSet True

-- | The attribute a legacy let evaluates to: upstream's @body@ symbol.
legacyLetBody :: Text
legacyLetBody = "body"

parseLetBindings :: Parser [Binding]
parseLetBindings = go noneDefined
  where
    go defined = do
      tok <- peek
      case tok of
        TokIn -> pure (definedBindings defined)
        TokInherit -> parseInherit >>= foldM defineBinding defined >>= go
        _ -> parseNamedBinding >>= defineBinding defined >>= go

parseIf :: Parser Expr
parseIf = do
  expect TokIf
  cond <- parseExpr
  expect TokThen
  thenExpr <- parseExpr
  expect TokElse
  EIf cond thenExpr <$> parseExpr

parseWith :: Parser Expr
parseWith = do
  expect TokWith
  env <- parseExpr
  expect TokSemicolon
  EWith env <$> parseExpr

parseAssert :: Parser Expr
parseAssert = do
  expect TokAssert
  cond <- parseExpr
  expect TokSemicolon
  assertion cond <$> parseExpr

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

-- | Whether a token can start a simple expression ('parseAtom'), as an
-- argument and an element of a list do.  @let@ can, as the legacy
-- @let { ... }@; @if@, @with@ and @assert@ cannot.
canStartAtom :: Token -> Bool
canStartAtom (TokIdent _) = True
canStartAtom (TokInt _) = True
canStartAtom (TokFloat _) = True
canStartAtom (TokUri _) = True
canStartAtom (TokPath _) = True
canStartAtom (TokPathInterpStart _) = True
canStartAtom (TokSearchPath _) = True
canStartAtom TokStringOpen = True
canStartAtom TokIndStringOpen = True
canStartAtom TokLParen = True
canStartAtom TokLBrace = True
canStartAtom TokLBracket = True
canStartAtom TokRec = True
canStartAtom TokLet = True
canStartAtom _ = False
