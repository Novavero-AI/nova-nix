-- | Parser infrastructure: newtype, state, combinators.
--
-- Pure recursive descent on a token list. No Megaparsec, no Parsec.
-- Same cursor-passing pattern as nova-cache's NAR parser.
module Nix.Parser.Internal
  ( -- * Parser type
    Parser (..),
    ParseState (..),
    Failure,

    -- * Running
    runParser,

    -- * Combinators
    peek,
    peekMaybe,
    peekSecond,
    advance,
    expect,
    match,
    tryParserKeepError,
    deeperError,
    failWithError,
    failAs,
    atEnd,

    -- * Specific expects
    expectIdent,

    -- * Positions
    currentPos,

    -- * Names
    InternedNames (..),
    recordName,
    SymbolPlace,
    symbolPlace,
    statePlace,

    -- * Warnings
    warn,
    sourceBetween,

    -- * Errors
    parseError,

    -- * Token display
    showToken,
  )
where

import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32)
import Nix.ErrorText (sourceBetweenPositions)
import Nix.Expr.Types (SourceOrigin, SrcPos (..), sourceName)
import Nix.Parser.Lexer (Located (..), Token (..))
import Nix.Parser.ParseError (ParseError (..))
import Nix.Parser.ParseWarning (ParseWarning)

-- | Remaining tokens plus where they came from, for error messages and
-- the positions the parser records, and the symbol table the parse
-- interns its names into.
data ParseState = ParseState
  { psTokens :: ![Located],
    psOrigin :: !SourceOrigin,
    -- | The source the tokens were read from, as the lexer read it, which
    -- a warning quotes ('sourceBetween').
    psSource :: !ByteString,
    -- | The names the table held as the parse began.
    psInterned :: !InternedNames,
    -- | The names 'recordName' has noted, latest first.
    psNames :: ![Text],
    -- | The warnings raised so far, latest first ('warn').
    psWarnings :: ![ParseWarning],
    -- | Each name noted so far, numbered by the order it was first noted
    -- in.  Only a merge, the check of a lambda whose formals write two
    -- names twice each, and a parse whose variables fail to bind read it
    -- ('symbolPlace', 'statePlace'), so it is lazy, each name added on as
    -- it is noted: a parse that does none of them never builds it, and
    -- one that does builds it once, as far as it has noted.
    psFirstNoted :: Map Text Int
  }

-- | The names the symbol table a parse interns into holds as the parse
-- begins, each by its symbol's place there: the order the names were
-- interned in.  Upstream's parser interns into its evaluator's table, and
-- a merge reads a set literal's names in their symbols' order
-- ('SymbolPlace').  A session's table is read only while that session
-- lasts ('Nix.Eval.Symbol.symbolsInterned'), so a parse into it is forced
-- before the session ends.
newtype InternedNames = InternedNames (Text -> Maybe Word32)

-- | The name errors give the source being parsed.
psFile :: ParseState -> Text
psFile = sourceName . psOrigin

-- | A parser that consumes tokens and produces a value or fails.
newtype Parser a = Parser
  { unParser :: ParseState -> Either Failure (a, ParseState)
  }

-- | A parse that failed: the warnings raised on the way to the error,
-- latest first, and the error.  The state that held the warnings is gone
-- with the failure, and upstream's parser has printed each by then: it
-- warns as it reads, whether or not the source goes on to parse.
data Failure = Failure ![ParseWarning] !ParseError

-- | Fail with an error in a state, keeping the warnings raised so far.
failed :: ParseState -> ParseError -> Either Failure a
failed st = Left . Failure (psWarnings st)

instance Functor Parser where
  fmap f (Parser g) = Parser $ \st -> case g st of
    Left err -> Left err
    Right (val, rest) -> Right (f val, rest)

instance Applicative Parser where
  pure val = Parser $ \st -> Right (val, st)
  Parser pf <*> Parser pa = Parser $ \st -> case pf st of
    Left err -> Left err
    Right (f, st2) -> case pa st2 of
      Left err -> Left err
      Right (a, st3) -> Right (f a, st3)

instance Monad Parser where
  Parser pa >>= f = Parser $ \st -> case pa st of
    Left err -> Left err
    Right (a, st2) -> unParser (f a) st2

-- | Run a parser on a token list: the warnings it raised, in the order
-- it raised them, and its value with the state it ended in, or its
-- error.
runParser :: Parser a -> ParseState -> ([ParseWarning], Either ParseError (a, ParseState))
runParser (Parser p) st = case p st of
  Left (Failure warnings err) -> (reverse warnings, Left err)
  Right (val, final) -> (reverse (psWarnings final), Right (val, final))

-- | Peek at the next token without consuming it.
peek :: Parser Token
peek = Parser $ \st -> case psTokens st of
  (Located _ _ tok : _) -> Right (tok, st)
  [] -> failed st (makeEOF st)

-- | Peek at the next token, returning 'Nothing' at end of input.
peekMaybe :: Parser (Maybe Token)
peekMaybe = Parser $ \st -> case psTokens st of
  (Located _ _ tok : _) -> Right (Just tok, st)
  [] -> Right (Nothing, st)

-- | Peek at the token after the next one without consuming either,
-- returning 'Nothing' when there is none.
peekSecond :: Parser (Maybe Token)
peekSecond = Parser $ \st -> case psTokens st of
  (_ : Located _ _ tok : _) -> Right (Just tok, st)
  _ -> Right (Nothing, st)

-- | Consume the current token and return it.
advance :: Parser Token
advance = Parser $ \st -> case psTokens st of
  (Located _ _ tok : rest) -> Right (tok, st {psTokens = rest})
  [] -> failed st (makeEOF st)

-- | Consume and assert the next token matches.
expect :: Token -> Parser ()
expect expected = Parser $ \st -> case psTokens st of
  (Located ln col tok : rest)
    | tok == expected -> Right ((), st {psTokens = rest})
    | otherwise ->
        failed
          st
          ParseError
            { peFile = psFile st,
              peLine = ln,
              peCol = col,
              peMessage =
                "expected " <> showToken expected <> " but got " <> showToken tok
            }
  [] ->
    failed
      st
      ParseError
        { peFile = psFile st,
          peLine = 0,
          peCol = 0,
          peMessage = "expected " <> showToken expected <> " but got end of input"
        }

-- | If the next token matches, consume it and return 'True'.
match :: Token -> Parser Bool
match tok = Parser $ \st -> case psTokens st of
  (Located _ _ t : rest)
    | t == tok -> Right (True, st {psTokens = rest})
  _ -> Right (False, st)

-- | Backtracking that keeps the failure, for alternation between
-- competing readings, where the failure of the one abandoned may be the
-- true one: a failure deep in a lambda body would otherwise surface as
-- the attr-set branch's complaint at the top of the file.  The state is
-- restored, so the reading's names and warnings go with it unless its
-- failure is the one raised in the end ('failAs').
tryParserKeepError :: Parser a -> Parser (Either Failure a)
tryParserKeepError (Parser p) = Parser $ \st -> case p st of
  Left failure -> Right (Left failure, st)
  Right (val, st2) -> Right (Right val, st2)

-- | Of two competing failures, the one that got further into the
-- input; upstream's LR parser never backtracks, so its errors sit at
-- the true site, and reporting the deeper branch is the closest a
-- backtracking parser comes to that.  End-of-input errors carry the
-- position of the lexer's closing 'TokEOF', just past the source's last
-- byte or the NUL that ends it, so they rank past every error before it:
-- end of input is the furthest a branch can get.  An error raised with no token left carries
-- (0,0) and ranks past every positioned error.  Ties keep the second
-- failure.
deeperError :: Failure -> Failure -> Failure
deeperError a@(Failure _ errA) b@(Failure _ errB)
  | rank errA > rank errB = a
  | otherwise = b
  where
    rank e = case (peLine e, peCol e) of
      (0, 0) -> (maxBound, maxBound)
      pos -> pos

-- | Fail with an already-built error, position included.
failWithError :: ParseError -> Parser a
failWithError err = Parser (`failed` err)

-- | Fail as a reading tried before failed ('tryParserKeepError'), with
-- the warnings it had raised.
failAs :: Failure -> Parser a
failAs failure = Parser $ \_ -> Left failure

-- | Check if we've consumed all tokens.
atEnd :: Parser Bool
atEnd = Parser $ \st -> case psTokens st of
  (Located _ _ TokEOF : _) -> Right (True, st)
  [] -> Right (True, st)
  _ -> Right (False, st)

-- | Raise a parse error at the current position.
parseError :: Text -> Parser a
parseError msg = Parser $ \st -> case psTokens st of
  (Located ln col _ : _) ->
    failed st ParseError {peFile = psFile st, peLine = ln, peCol = col, peMessage = msg}
  [] -> failed st (makeEOF st)

-- | Consume and return an identifier, or fail.
expectIdent :: Parser Text
expectIdent = Parser $ \st -> case psTokens st of
  (Located _ _ (TokIdent name) : rest) -> Right (name, st {psTokens = rest})
  (Located ln col tok : _) ->
    failed
      st
      ParseError
        { peFile = psFile st,
          peLine = ln,
          peCol = col,
          peMessage = "expected identifier but got " <> showToken tok
        }
  [] ->
    failed
      st
      ParseError
        { peFile = psFile st,
          peLine = 0,
          peCol = 0,
          peMessage = "expected identifier but got end of input"
        }

-- | The position of the next token, without consuming it.  Upstream
-- records a construct at its first token's start (@ParserState::at@,
-- parser-state.hh at 2.24.9), so taking this before a construct's first
-- token gives the position upstream gives it.
currentPos :: Parser SrcPos
currentPos = Parser $ \st -> case psTokens st of
  (Located ln col _ : _) -> Right (SrcPos (psOrigin st) ln col, st)
  [] -> failed st (makeEOF st)

-- | Note a name at a point where upstream's parser interns one (a
-- @symbols.create@ in parser.y at 2.24.9).  The names are parser state,
-- so a reading the parser backtracks out of takes its names with it, as
-- the actions of a stack bison's GLR parser drops never run.
recordName :: Text -> Parser ()
recordName name = Parser $ \st ->
  let noted = psFirstNoted st
   in Right ((), st {psNames = name : psNames st, psFirstNoted = Map.insertWith (\_ first -> first) name (Map.size noted) noted})

-- | Raise a warning at a point where upstream's parser prints one.  The
-- warnings are parser state, so a reading the parser backtracks out of
-- takes its warnings with it.
warn :: ParseWarning -> Parser ()
warn warning = Parser $ \st -> Right ((), st {psWarnings = warning : psWarnings st})

-- | The source from one position up to another
-- ('sourceBetweenPositions').
sourceBetween :: SrcPos -> SrcPos -> Parser ByteString
sourceBetween from upTo = Parser $ \st -> Right (sourceBetweenPositions from upTo (psSource st), st)

-- | Where a name's symbol stands in the table a parse interns into: held
-- before the parse began, at its place there, or interned by the parse,
-- after all of those, in the order the parse first interned it.
data SymbolPlace = HeldBefore !Word32 | InternedHere !Int
  deriving (Eq, Ord)

-- | The place of each name the parse has noted so far ('recordName'),
-- which every name a binding defines is, as the binding is read; any
-- other comes last.
symbolPlace :: Parser (Text -> SymbolPlace)
symbolPlace = Parser $ \st -> Right (statePlace st, st)

-- | Where a name's symbol stands in the table a parse in the state given
-- interns into: its place there if the table held it before the parse,
-- else the order the parse first noted it in, last if neither
-- ('symbolPlace').
statePlace :: ParseState -> Text -> SymbolPlace
statePlace st name = maybe (InternedHere (Map.findWithDefault maxBound name (psFirstNoted st))) HeldBefore (held name)
  where
    InternedNames held = psInterned st

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

makeEOF :: ParseState -> ParseError
makeEOF st =
  ParseError
    { peFile = psFile st,
      peLine = 0,
      peCol = 0,
      peMessage = "unexpected end of input"
    }

-- | Render a token as the human-readable phrase used in parse-error messages.
showToken :: Token -> Text
showToken TokEOF = "end of input"
showToken TokIf = "'if'"
showToken TokThen = "'then'"
showToken TokElse = "'else'"
showToken TokLet = "'let'"
showToken TokIn = "'in'"
showToken TokWith = "'with'"
showToken TokAssert = "'assert'"
showToken TokRec = "'rec'"
showToken TokInherit = "'inherit'"
showToken TokOrKw = "'or'"
showToken (TokIdent name) = "identifier '" <> name <> "'"
showToken (TokInt n) = "integer " <> T.pack (show n)
showToken (TokFloat d) = "float " <> T.pack (show d)
showToken (TokUri u) = "URI '" <> u <> "'"
showToken (TokPath p) = "path '" <> p <> "'"
showToken (TokPathInterpStart p) = "path '" <> p <> "'"
showToken (TokPathLit p) = "path piece '" <> p <> "'"
showToken TokPathEnd = "end of path"
showToken (TokSearchPath p) = "search path '<" <> p <> ">'"
showToken TokStringOpen = "'\"'"
showToken TokStringClose = "'\"'"
showToken TokIndStringOpen = "'''"
showToken TokIndStringClose = "'''"
showToken (TokStringLit _) = "string literal"
showToken (TokStringEsc _) = "string escape"
showToken TokInterpOpen = "'${'"
showToken TokInterpClose = "'}'"
showToken TokPlus = "'+'"
showToken TokMinus = "'-'"
showToken TokStar = "'*'"
showToken TokSlash = "'/'"
showToken TokConcat = "'++'"
showToken TokUpdate = "'//'"
showToken TokNot = "'!'"
showToken TokAnd = "'&&'"
showToken TokOr = "'||'"
showToken TokImpl = "'->'"
showToken TokEq = "'=='"
showToken TokNeq = "'!='"
showToken TokLt = "'<'"
showToken TokLte = "'<='"
showToken TokGt = "'>'"
showToken TokGte = "'>='"
showToken TokQuestion = "'?'"
showToken TokDot = "'.'"
showToken TokEllipsis = "'...'"
showToken TokAt = "'@'"
showToken TokColon = "':'"
showToken TokSemicolon = "';'"
showToken TokAssign = "'='"
showToken TokComma = "','"
showToken TokLParen = "'('"
showToken TokRParen = "')'"
showToken TokLBrace = "'{'"
showToken TokRBrace = "'}'"
showToken TokLBracket = "'['"
showToken TokRBracket = "']'"
