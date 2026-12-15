{-# LANGUAGE LambdaCase #-}

-- | Tests of the lexer, the parser and scope resolution.
module Test.Parser
  ( testExprTypes,
    testLexer,
    testPathTokens,
    testShownExpr,
    testLineEndings,
    testParserExprs,
    testParserErrors,
    testParseWarnings,
    testParseWarningsIO,
    testSourceBytes,
    testStringAttrKeys,
    testParserIntegration,
    testCurPos,
    testStaticGlobalsSync,
    testUndefinedVariables,
    testUndefinedVariablesIO,
    testSourceBytesIO,
  )
where

import Control.Exception (bracket_, evaluate)
import Control.Monad (when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (find, unfoldr)
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import Data.Word (Word8)
import Foreign.Ptr (castPtr)
import Nix.Builtins (builtinEnv, rootScopeNames)
import Nix.ErrorText (codeLines, lineNumberWidth)
import Nix.Eval (NixValue (..), currentSystemStr, emptyContext, unrestrictedPolicy)
import Nix.Eval.CEnv (cenvNameTable)
import Nix.Eval.IO (newEvalStateWith)
import Nix.Eval.Types (AttrSet (..), Env (..), attrSetKeys)
import Nix.Expr.Resolve (SymbolOrder (..), UnboundVariable (..), impureOnlyGlobalNames, resolveVars, staticGlobalNames)
import Nix.Expr.Show (assertion, shownExpr)
import Nix.Expr.Types
import Nix.Host (Host (..))
import Nix.Logger (Level (..), plainLogger)
import Nix.Parser (Parse (..), ParseError (..), ParseWarning (..), SourceError (..), lfLineEndings, parseNix, parsedExpr, parsedNames, renderParseWarning, renderSourceError)
import Nix.Parser.Lexer (Located (..), Token (..), positionAfter, tokenize)
import Nix.Parser.ParseError (renderParseError)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, getTemporaryDirectory, removeDirectoryRecursive)
import System.FilePath ((</>))
import System.Timeout (timeout)
import Test.Harness (TestResult (..), andThen, assertEqual, assertEval, assertEvalError, assertEvalFail, assertLeft, assertParse, assertParseFail, assertParseIn, assertRight, emits, evalNix, evalNixBytes, evalNixBytesOn, evalNixIO, evalNixIOIn, evalNixIOStoreDir, evalNixWith, jsonInFile, nixQuotedPath, positionJson, positionsFile, purePolicy, runTest, runTestIO, runTestM, testBaseDir, testOrigin, testPos, testSessionStore, testVar, textLogger, upstreamBaseEnvNames, walkWatchdogMicros)
import qualified Test.QuickCheck as QC

-- ---------------------------------------------------------------------------
-- Test harness
-- ---------------------------------------------------------------------------

-- | Helper: extract just token types from Located list (drop positions and EOF).
tokenTypes :: [Located] -> [Token]
tokenTypes = filter (/= TokEOF) . map locToken

-- | The syntax error a source fails to parse with.
syntaxErrorOf :: Text -> Either Text ParseError
syntaxErrorOf = syntaxErrorOfBytes . TE.encodeUtf8

-- | A source's report where it fails to parse or bind, as
-- 'renderSourceError' lays it out.
reported :: BS.ByteString -> Either Text ()
reported source = either (Left . renderSourceError) (const (Right ())) (parseResult (parseNix PosixHost testBaseDir testOrigin source))

-- | 'syntaxErrorOf' over source bytes, which need not be UTF-8.
syntaxErrorOfBytes :: BS.ByteString -> Either Text ParseError
syntaxErrorOfBytes = syntaxErrorOfBytesOn PosixHost

-- | 'syntaxErrorOfBytes' for source read on a host.
syntaxErrorOfBytesOn :: Host -> BS.ByteString -> Either Text ParseError
syntaxErrorOfBytesOn host source = case parseResult (parseNix host testBaseDir testOrigin source) of
  Left (SyntaxError _ err _) -> Right err
  Left other -> Left ("expected a syntax error, got " <> T.pack (show other))
  Right _ -> Left "parsed unexpectedly"

-- | The source that a failure to parse or bind source bytes read on a host
-- holds, which the failure's position is in.
carriedSourceOn :: Host -> BS.ByteString -> Either Text BS.ByteString
carriedSourceOn host source = case parseResult (parseNix host testBaseDir testOrigin source) of
  Left (SyntaxError _ _ carried) -> Right carried
  Left (UndefinedVariable _ carried) -> Right carried
  Right _ -> Left "parsed unexpectedly"

-- ---------------------------------------------------------------------------
-- Tests: Expr types (existing)
-- ---------------------------------------------------------------------------

testExprTypes :: IO [Bool]
testExprTypes = do
  putStrLn "expr/types"
  sequence
    [ runTest "int literal" $
        assertEqual "ELit NixInt" (ELit (NixInt 42)) (ELit (NixInt 42)),
      runTest "bool literal" $
        assertEqual "ELit NixBool" (ELit (NixBool True)) (ELit (NixBool True)),
      runTest "null literal" $
        assertEqual "ELit NixNull" (ELit NixNull) (ELit NixNull),
      runTest "var" $
        assertEqual "EVar" (testVar "x") (testVar "x"),
      runTest "string parts" $
        let parts = [StrLit "hello ", StrInterp (testVar "name")]
         in assertEqual "EStr" (EStr parts) (EStr parts),
      runTest "binary op" $
        let expr = EBinary OpAdd (ELit (NixInt 1)) (ELit (NixInt 2))
         in assertEqual "EBinary" expr expr,
      runTest "lambda" $
        let expr = ELambda (testPos 1 1) (FormalName "x") (testVar "x") NoCaptureInfo
         in assertEqual "ELambda" expr expr,
      runTest "let binding" $
        let expr = ELet [NamedBinding (testPos 1 5) (StaticKey "x") (ELit (NixInt 1))] (testVar "x") NoCaptureInfo
         in assertEqual "ELet" expr expr,
      runTest "attrs" $
        let expr = EAttrs False [NamedBinding (testPos 1 3) (StaticKey "a") (ELit (NixInt 1))] NoCaptureInfo
         in assertEqual "EAttrs" expr expr,
      runTest "if-then-else" $
        let expr = EIf (ELit (NixBool True)) (ELit (NixInt 1)) (ELit (NixInt 2))
         in assertEqual "EIf" expr expr
    ]

-- ---------------------------------------------------------------------------
-- Tests: Lexer
-- ---------------------------------------------------------------------------

testLexer :: IO [Bool]
testLexer = do
  putStrLn "parser/lexer"
  sequence
    [ runTest "integer" $
        assertRight "lex int" (tokenize "<test>" "42") $ \toks ->
          assertEqual "tokens" [TokInt 42] (tokenTypes toks),
      runTest "float" $
        assertRight "lex float" (tokenize "<test>" "3.14") $ \toks ->
          assertEqual "tokens" [TokFloat 3.14] (tokenTypes toks),
      runTest "trailing-dot float lexes as one float token" $
        assertRight "lex trailing-dot" (tokenize "<test>" "12.") $ \toks ->
          assertEqual "tokens" [TokFloat 12.0] (tokenTypes toks),
      -- Maximal munch: a dot-led run with a /-segment is one PATH token
      -- (upstream's PATH regex), while a slashless dot-run is not.
      runTest "dot-relative path lexes as one token" $
        assertRight "lex dot-path" (tokenize "<test>" ".github/x") $ \toks ->
          assertEqual "tokens" [TokPath ".github/x"] (tokenTypes toks),
      runTest "leading-dot float still lexes as float" $
        assertRight "lex dot-float" (tokenize "<test>" ".5") $ \toks ->
          assertEqual "tokens" [TokFloat 0.5] (tokenTypes toks),
      runTest "trailing-dot float with exponent lexes as one float token" $
        assertRight "lex trailing-dot-exp" (tokenize "<test>" "12.e2") $ \toks ->
          assertEqual "tokens" [TokFloat 1200.0] (tokenTypes toks),
      -- Float literals convert with a single rounding (strtod semantics).
      -- The exact value here sits between representable ..992 and ..994,
      -- nearer ..994; rounding whole and fraction separately lands on ..992.
      runTest "float literal rounds once at the 2^53 boundary" $
        assertRight "lex float-tie" (tokenize "<test>" "9007199254740993.5") $ \toks ->
          assertEqual "tokens" [TokFloat 9007199254740994.0] (tokenTypes toks),
      -- A float 10 ^^ exponent overflows on subnormals and flushes to 0.
      runTest "subnormal float literal survives" $
        assertRight "lex float-subnormal" (tokenize "<test>" "1.0e-320") $ \toks ->
          assertEqual "tokens" [TokFloat 1.0e-320] (tokenTypes toks),
      -- Bounded number lexing: a literal's cost must follow its length,
      -- never its exponent's magnitude, and megadigit literals must
      -- resolve promptly.  The watchdog turns a cost regression into a
      -- FAIL instead of a stuck suite; the checks force full values.
      runTestM "huge positive exponent saturates to Infinity" $ do
        let saturated = case tokenize "<test>" "1.0e999999999" of
              Right toks | [TokFloat f] <- tokenTypes toks -> isInfinite f && f > 0
              _ -> False
        outcome <- timeout walkWatchdogMicros (evaluate saturated)
        pure $ case outcome of
          Just True -> Pass
          Just False -> Fail "wrong tokens for a huge positive exponent"
          Nothing -> Fail "lexing did not return promptly",
      runTestM "huge negative exponent saturates to zero" $ do
        let flushed = case tokenize "<test>" "1.0e-999999999" of
              Right toks -> tokenTypes toks == [TokFloat 0.0]
              Left _ -> False
        outcome <- timeout walkWatchdogMicros (evaluate flushed)
        pure $ case outcome of
          Just True -> Pass
          Just False -> Fail "wrong tokens for a huge negative exponent"
          Nothing -> Fail "lexing did not return promptly",
      runTestM "zero mantissa ignores a huge exponent" $ do
        let zeroed = case tokenize "<test>" "0.0e999999999" of
              Right toks -> tokenTypes toks == [TokFloat 0.0]
              Left _ -> False
        outcome <- timeout walkWatchdogMicros (evaluate zeroed)
        pure $ case outcome of
          Just True -> Pass
          Just False -> Fail "wrong tokens for a zero mantissa"
          Nothing -> Fail "lexing did not return promptly",
      runTestM "megadigit integer literal rejects promptly" $ do
        let rejected = case tokenize "<test>" (BS8.replicate 1000000 '9') of
              Left _ -> True
              Right _ -> False
        outcome <- timeout walkWatchdogMicros (evaluate rejected)
        pure $ case outcome of
          Just True -> Pass
          Just False -> Fail "megadigit literal was not rejected"
          Nothing -> Fail "range rejection did not return promptly",
      runTestM "megadigit mantissa still rounds correctly" $ do
        -- 1.999...9e5 sits within half an ulp of 200000.0; the kept-768
        -- digits plus the sticky digit must round it there.
        let rounded = case tokenize "<test>" ("1." <> BS8.replicate 1000000 '9' <> "e5") of
              Right toks -> tokenTypes toks == [TokFloat 200000.0]
              Left _ -> False
        outcome <- timeout walkWatchdogMicros (evaluate rounded)
        pure $ case outcome of
          Just True -> Pass
          Just False -> Fail "wrong rounding for a megadigit mantissa"
          Nothing -> Fail "lexing did not return promptly",
      -- Upstream's lexer reads true, false and null as identifiers (its ID
      -- rule in lexer.l), names its base environment binds.
      runTest "true, false and null are identifiers" $
        assertRight "lex true false null" (tokenize "<test>" "true false null") $ \toks ->
          assertEqual "tokens" [TokIdent "true", TokIdent "false", TokIdent "null"] (tokenTypes toks),
      runTest "identifier" $
        assertRight "lex ident" (tokenize "<test>" "foo") $ \toks ->
          assertEqual "tokens" [TokIdent "foo"] (tokenTypes toks),
      runTest "hyphened identifier" $
        assertRight "lex hyphened" (tokenize "<test>" "hello-world") $ \toks ->
          assertEqual "tokens" [TokIdent "hello-world"] (tokenTypes toks),
      runTest "path ./foo" $
        assertRight "lex path" (tokenize "<test>" "./foo") $ \toks ->
          assertEqual "tokens" [TokPath "./foo"] (tokenTypes toks),
      runTest "path ~/foo" $
        assertRight "lex path home" (tokenize "<test>" "~/foo") $ \toks ->
          assertEqual "tokens" [TokPath "~/foo"] (tokenTypes toks),
      runTest "search path" $
        assertRight "lex search path" (tokenize "<test>" "<nixpkgs>") $ \toks ->
          assertEqual "tokens" [TokSearchPath "nixpkgs"] (tokenTypes toks),
      runTest "URI" $
        assertRight "lex uri" (tokenize "<test>" "https://example.com") $ \toks ->
          assertEqual "tokens" [TokUri "https://example.com"] (tokenTypes toks),
      -- Upstream URI = [a-zA-Z][a-zA-Z0-9+.-]*:[uri-char]+ with flex
      -- maximal munch: no // required, and the URI beats identifiers,
      -- keywords, and the lambda colon when it matches more characters.
      runTest "scheme-only URI x:y" $
        assertRight "lex uri x:y" (tokenize "<test>" "x:y") $ \toks ->
          assertEqual "tokens" [TokUri "x:y"] (tokenTypes toks),
      runTest "scheme-only URI mailto" $
        assertRight "lex uri mailto" (tokenize "<test>" "mailto:foo@example.com") $ \toks ->
          assertEqual "tokens" [TokUri "mailto:foo@example.com"] (tokenTypes toks),
      runTest "URI scheme allows + . -" $
        assertRight "lex uri scheme" (tokenize "<test>" "a+b.c:d") $ \toks ->
          assertEqual "tokens" [TokUri "a+b.c:d"] (tokenTypes toks),
      runTest "URI beats keyword by maximal munch" $
        assertRight "lex uri keyword" (tokenize "<test>" "then:x") $ \toks ->
          assertEqual "tokens" [TokUri "then:x"] (tokenTypes toks),
      runTest "hash is not a URI char (starts a comment)" $
        assertRight "lex uri hash" (tokenize "<test>" "http://a#frag") $ \toks ->
          assertEqual "tokens" [TokUri "http://a"] (tokenTypes toks),
      runTest "apostrophe and star are URI chars" $
        assertRight "lex uri quote star" (tokenize "<test>" "http://e.com/a'b*c") $ \toks ->
          assertEqual "tokens" [TokUri "http://e.com/a'b*c"] (tokenTypes toks),
      runTest "lambda colon needs the space" $
        assertRight "lex lambda colon" (tokenize "<test>" "x: y") $ \toks ->
          assertEqual "tokens" [TokIdent "x", TokColon, TokIdent "y"] (tokenTypes toks),
      runTest "underscore cannot start a URI scheme" $
        assertRight "lex underscore colon" (tokenize "<test>" "_a:b") $ \toks ->
          assertEqual "tokens" [TokIdent "_a", TokColon, TokIdent "b"] (tokenTypes toks),
      -- Raw CR/CRLF normalizes to LF in double-quoted strings (upstream
      -- unescapeStr); an escaped CR survives; indented strings keep CR
      -- verbatim because upstream's IND_STRING chunks skip unescapeStr.
      runTest "CRLF in double-quoted string normalizes to LF" $
        assertRight "lex crlf string" (tokenize "<test>" "\"a\r\nb\"") $ \toks ->
          assertEqual "tokens" [TokStringOpen, TokStringLit "a\nb", TokStringClose] (tokenTypes toks),
      runTest "lone CR in double-quoted string normalizes to LF" $
        assertRight "lex cr string" (tokenize "<test>" "\"a\rb\"") $ \toks ->
          assertEqual "tokens" [TokStringOpen, TokStringLit "a\nb", TokStringClose] (tokenTypes toks),
      runTest "escaped CR stays a literal CR" $
        assertRight "lex escaped cr" (tokenize "<test>" "\"a\\\rb\"") $ \toks ->
          assertEqual "tokens" [TokStringOpen, TokStringLit "a\rb", TokStringClose] (tokenTypes toks),
      runTest "indented string keeps CRLF verbatim" $
        assertRight "lex ind crlf" (tokenize "<test>" "''a\r\nb''") $ \toks ->
          assertEqual "tokens" [TokIndStringOpen, TokStringLit "a\r\nb", TokIndStringClose] (tokenTypes toks),
      -- The opener is '' with an optional run of spaces and one newline
      -- (upstream lexer.l); a tab is not part of it.
      runTest "indented string opener consumes trailing spaces and newline" $
        assertRight "lex ind opener" (tokenize "<test>" "''  \n  a''") $ \toks ->
          assertEqual "tokens" [TokIndStringOpen, TokStringLit "  a", TokIndStringClose] (tokenTypes toks),
      runTest "indented string opener stops at a tab" $
        assertRight "lex ind opener tab" (tokenize "<test>" "''\t\na''") $ \toks ->
          assertEqual "tokens" [TokIndStringOpen, TokStringLit "\t\na", TokIndStringClose] (tokenTypes toks),
      -- A run of an indented string ends where upstream's rule for one
      -- ends (lexer.l): a dollar pairs with the byte after it unless that
      -- is a brace or a quote, and a quote with the byte after it unless
      -- that is a quote or a dollar.  One that pairs with nothing is a
      -- token of its own, as an escape is.
      runTest "a dollar before a quote in an indented string is a token of its own" $
        assertRight "lex ind dollar" (tokenize "<test>" "''a$'b''") $ \toks ->
          assertEqual "tokens" [TokIndStringOpen, TokStringLit "a", TokStringEsc "$", TokStringLit "'b", TokIndStringClose] (tokenTypes toks),
      runTest "a quote before a dollar in an indented string is a token of its own" $
        assertRight "lex ind quote" (tokenize "<test>" "''a'$b''") $ \toks ->
          assertEqual "tokens" [TokIndStringOpen, TokStringLit "a", TokStringEsc "'", TokStringLit "$b", TokIndStringClose] (tokenTypes toks),
      runTest "a dollar after a dollar in an indented string is the byte it pairs with" $
        assertRight "lex ind dollars" (tokenize "<test>" "''a$$'b$$$'c''") $ \toks ->
          assertEqual "tokens" [TokIndStringOpen, TokStringLit "a$$'b$$", TokStringEsc "$", TokStringLit "'c", TokIndStringClose] (tokenTypes toks),
      runTest "a dollar and a quote that pair with other bytes stay in the run" $
        assertRight "lex ind paired" (tokenize "<test>" "''a$b'c $ ' d''") $ \toks ->
          assertEqual "tokens" [TokIndStringOpen, TokStringLit "a$b'c $ ' d", TokIndStringClose] (tokenTypes toks),
      runTest "a dollar and a quote alone at the end of an indented string are tokens of their own" $
        assertRight "lex ind ends" (tokenize "<test>" "[ ''a$'' ''b'${c}'' ]") $ \toks ->
          assertEqual "tokens" [TokLBracket, TokIndStringOpen, TokStringLit "a", TokStringEsc "$", TokIndStringClose, TokIndStringOpen, TokStringLit "b", TokStringEsc "'", TokInterpOpen, TokIdent "c", TokInterpClose, TokIndStringClose, TokRBracket] (tokenTypes toks),
      runTest "an escaped dollar before a brace in an indented string is the dollar alone" $
        assertRight "lex ind escaped dollar" (tokenize "<test>" "''a''${b}''") $ \toks ->
          assertEqual "tokens" [TokIndStringOpen, TokStringLit "a", TokStringEsc "$", TokStringLit "{b}", TokIndStringClose] (tokenTypes toks),
      runTest "multi-char operators" $
        assertRight "lex ops" (tokenize "<test>" "++ // -> == != && || <= >=") $ \toks ->
          assertEqual
            "tokens"
            [TokConcat, TokUpdate, TokImpl, TokEq, TokNeq, TokAnd, TokOr, TokLte, TokGte]
            (tokenTypes toks),
      runTest "single-char operators" $
        assertRight "lex single ops" (tokenize "<test>" "+ - * ! ? < >") $ \toks ->
          assertEqual
            "tokens"
            [TokPlus, TokMinus, TokStar, TokNot, TokQuestion, TokLt, TokGt]
            (tokenTypes toks),
      runTest "division vs path" $
        assertRight "lex div" (tokenize "<test>" "6 / 3") $ \toks ->
          assertEqual "tokens" [TokInt 6, TokSlash, TokInt 3] (tokenTypes toks),
      runTest "string tokens" $
        assertRight "lex string" (tokenize "<test>" "\"hello\"") $ \toks ->
          assertEqual
            "tokens"
            [TokStringOpen, TokStringLit "hello", TokStringClose]
            (tokenTypes toks),
      runTest "empty string" $
        assertRight "lex empty string" (tokenize "<test>" "\"\"") $ \toks ->
          assertEqual
            "tokens"
            [TokStringOpen, TokStringClose]
            (tokenTypes toks),
      runTest "string interpolation tokens" $
        assertRight "lex interp" (tokenize "<test>" "\"a${x}b\"") $ \toks ->
          assertEqual
            "tokens"
            [ TokStringOpen,
              TokStringLit "a",
              TokInterpOpen,
              TokIdent "x",
              TokInterpClose,
              TokStringLit "b",
              TokStringClose
            ]
            (tokenTypes toks),
      runTest "line comment" $
        assertRight "lex comment" (tokenize "<test>" "# comment\n42") $ \toks ->
          assertEqual "tokens" [TokInt 42] (tokenTypes toks),
      runTest "block comment" $
        assertRight "lex block comment" (tokenize "<test>" "/* comment */ 42") $ \toks ->
          assertEqual "tokens" [TokInt 42] (tokenTypes toks),
      -- Upstream's comment rules match only a closed comment (lexer.l), so
      -- at an opener no close follows its catch-all reads the slash, and
      -- then the star.  No expression starts with a star, so the parse
      -- fails at whichever of the two its grammar refuses, as upstream's
      -- does, and nothing after them is read: a byte there that starts no
      -- token, or a string that is never closed, is not what is refused.
      runTest "a block comment that is never closed is a slash and a star, and nothing after" $
        assertRight "lex unclosed" (tokenize "<test>" "1 /* a 'b \"c") $ \toks ->
          assertEqual "tokens" [TokInt 1, TokSlash, TokStar] (tokenTypes toks),
      runTest "a block comment that is never closed is refused at its slash or its star" $
        let sources =
              [ ("1 /* a", (1, 4)),
                ("/* a", (1, 1)),
                ("[ 1 /* ]", (1, 5)),
                ("1 /* a */ /* b", (1, 12)),
                ("1 /*\n a", (1, 4)),
                ("1 /* 'a", (1, 4)),
                ("1 /* \"a", (1, 4)),
                ("1 /* see `f`", (1, 4)),
                ("\"${1 /* }\"", (1, 7))
              ]
         in assertEqual "positions" [(source, Right at) | (source, at) <- sources] [(source, (\err -> (peLine err, peCol err)) <$> syntaxErrorOf source) | (source, _) <- sources],
      runTest "ellipsis" $
        assertRight "lex ellipsis" (tokenize "<test>" "...") $ \toks ->
          assertEqual "tokens" [TokEllipsis] (tokenTypes toks),
      runTest "punctuation" $
        assertRight "lex punct" (tokenize "<test>" ". @ : ; = ,") $ \toks ->
          assertEqual
            "tokens"
            [TokDot, TokAt, TokColon, TokSemicolon, TokAssign, TokComma]
            (tokenTypes toks),
      runTest "delimiters" $
        assertRight "lex delimiters" (tokenize "<test>" "( ) { } [ ]") $ \toks ->
          assertEqual
            "tokens"
            [TokLParen, TokRParen, TokLBrace, TokRBrace, TokLBracket, TokRBracket]
            (tokenTypes toks),
      runTest "keywords" $
        assertRight "lex keywords" (tokenize "<test>" "if then else let in with assert rec inherit") $ \toks ->
          assertEqual
            "tokens"
            [TokIf, TokThen, TokElse, TokLet, TokIn, TokWith, TokAssert, TokRec, TokInherit]
            (tokenTypes toks),
      -- Upstream's lexer has a rule for or as it has for if (OR_KW in
      -- lexer.l), which the longer match of an identifier beats.
      runTest "or is a keyword of its own" $
        assertRight "lex or" (tokenize "<test>" "or or' or_ nor") $ \toks ->
          assertEqual "tokens" [TokOrKw, TokIdent "or'", TokIdent "or_", TokIdent "nor"] (tokenTypes toks),
      runTest "string escape sequences" $
        assertRight "lex escapes" (tokenize "<test>" "\"\\n\\t\\\\\\\"\"") $ \toks ->
          assertEqual
            "tokens"
            [TokStringOpen, TokStringLit "\n\t\\\"", TokStringClose]
            (tokenTypes toks),
      runTest "a string keeps bytes that are not UTF-8" $
        assertRight "lex invalid UTF-8" (tokenize "<test>" (BS.pack [0x22, 0x61, 0xFF, 0xC3, 0x28, 0x22])) $ \toks ->
          assertEqual "tokens" [TokStringOpen, TokStringLit (BS.pack [0x61, 0xFF, 0xC3, 0x28]), TokStringClose] (tokenTypes toks),
      -- Upstream's column is one past a position's byte offset from the
      -- start of its line (PosTable::operator[], nixexpr.cc at 2.24.9), so
      -- the e-acute's two bytes take two columns and x is at 6.
      runTest "columns count bytes" $
        assertRight "lex columns" (tokenize "<test>" (TE.encodeUtf8 "\"\233\" x")) $ \toks ->
          assertEqual "x" [(1, 6)] [(locLine tok, locCol tok) | tok <- toks, locToken tok == TokIdent "x"],
      runTest "a syntax error's column counts the bytes before it" $
        assertRight "error column" (syntaxErrorOf "\"\233\" )") $ \err ->
          assertEqual "position" (1, 6) (peLine err, peCol err),
      runTest "an escaped newline in an indented string ends a line" $
        assertRight "lex escaped newline" (tokenize "<test>" "''a''\\\n'' x") $ \toks ->
          assertEqual "x" [(2, 4)] [(locLine tok, locCol tok) | tok <- toks, locToken tok == TokIdent "x"],
      -- Upstream's ID class is ASCII (lexer.l), so a letter outside it is
      -- the character no rule but the catch-all takes.
      runTest "a letter outside ASCII starts no token" $
        assertEqual "message" (Left "unexpected character: \233") (lexOutcome (TE.encodeUtf8 "\233")),
      runTest "a byte that is no character is named as a byte" $
        assertEqual "message" (Left "unexpected byte 0xff") (lexOutcome (BS.pack [0xFF])),
      -- Upstream's whitespace is [ \t\r\n] (lexer.l).
      runTest "a vertical tab is not whitespace" $
        assertEqual "message" (Left "unexpected character: \v") (lexOutcome "1\v")
    ]
  where
    lexOutcome source = either (Left . peMessage) (Right . length) (tokenize "<test>" source)

-- ---------------------------------------------------------------------------
-- Tests: Line endings
-- ---------------------------------------------------------------------------

-- | A line ends at an LF, a CRLF or a bare CR, as upstream's position
-- table splits a source (@Pos::LinesIterator@, position.cc at 2.24.9), and
-- a line comment ends before the first CR or LF (@\#[^\\r\\n]*@, lexer.l).
testLineEndings :: IO [Bool]
testLineEndings = do
  putStrLn "parser/line-endings"
  let quickCheckPasses property = do
        result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} property
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))
      positionsIn label source expected =
        assertRight label (tokenize "<test>" source) $ \toks ->
          assertEqual label expected [(locLine tok, locCol tok) | tok <- toks, locToken tok /= TokEOF]
      xAt label source expected =
        assertRight label (tokenize "<test>" source) $ \toks ->
          assertEqual label [expected] [(locLine tok, locCol tok) | tok <- toks, locToken tok == TokIdent "x"]
      hosts = [minBound .. maxBound :: Host]
      windowsReads label source expected = assertEqual label (Right (VStr expected emptyContext)) (evalNixBytesOn WindowsHost source)
      errorAt err = (peLine err, peCol err, peMessage err)
      parsedOn host source = show (parseNix host testBaseDir testOrigin source)
  sequence
    [ runTest "a line comment ends at a carriage return" $
        assertEval "comment" "# c\r1" (VInt 1),
      runTest "a line comment's CRLF ends one line" $
        xAt "comment crlf" "# c\r\nx" (2, 1),
      runTest "an LF, a CRLF and a bare CR each end one line" $
        positionsIn "endings" "a\nb\r\nc\rd" [(1, 1), (2, 1), (3, 1), (4, 1)],
      runTest "an LF before a CR ends a line of its own" $
        xAt "lf cr" "\n\rx" (3, 1),
      runTest "a bare CR ends a line in a block comment" $
        xAt "block comment" "/* a\r */ x" (2, 5),
      runTest "a bare CR ends a line in a double-quoted string" $
        xAt "string" "\"a\rb\" x" (2, 4),
      runTest "a bare CR ends a line in an indented string" $
        xAt "indented string" "''a\rb'' x" (2, 5),
      runTest "an escaped bare CR ends a line" $
        xAt "escaped cr" "\"\\\r\" x" (2, 3),
      -- The escape takes the CR and the string's next run its LF; the two
      -- are still one line ending.
      runTest "an escaped CR and the LF after it end one line" $
        xAt "escaped crlf" "\"\\\r\n\" x" (2, 3),
      runTest "an indented string's escaped CR and the LF after it end one line" $
        xAt "indented escaped crlf" "''a''\\\r\n'' x" (2, 4),
      -- Upstream's opener is @''(\ *\n)?@ (lexer.l): its newline is an LF,
      -- so after a CR the opening line is content.
      runTest "a CRLF after an indented string's opener is content" $
        assertRight "opener crlf" (tokenize "<test>" "''\r\na''") $ \toks ->
          assertEqual "tokens" [TokIndStringOpen, TokStringLit "\r\na", TokIndStringClose] (tokenTypes toks),
      -- Upstream puts an end-of-file syntax error at the end of the input
      -- (yyerror, parser.y at 2.24.9), which a trailing comment runs to.
      runTest "the end of input after a line comment is past the comment" $
        assertRight "eof after comment" (syntaxErrorOf "(\n# c") $ \err ->
          assertEqual "position" (2, 4) (peLine err, peCol err),
      -- On Windows a source's line endings read as LF ('lfLineEndings'),
      -- so what an indented string holds and where an error stands are
      -- those of the LF copy.  On any other host the source reaches the
      -- lexer as it is, and an indented string keeps each CR, as upstream's
      -- does.
      runTest "on Windows an indented string with CRLF line endings holds its LF copy's string" $
        windowsReads "crlf" "''\r\n  a\r\n  b\r\n''" "a\nb\n"
          `andThen` windowsReads "lf" "''\n  a\n  b\n''" "a\nb\n",
      runTest "on Windows an indented string with bare CR line endings holds its LF copy's string" $
        windowsReads "cr" "''\r  a\r  b\r''" "a\nb\n",
      runTest "on Windows an indented string's opener skips a CRLF and a bare CR as it skips an LF" $
        windowsReads "crlf" "''\r\nabc''" "abc"
          `andThen` windowsReads "spaces then crlf" "''  \r\nabc''" "abc"
          `andThen` windowsReads "cr" "''\rabc''" "abc"
          `andThen` windowsReads "lf" "''\nabc''" "abc",
      runTest "a double-quoted string reads a CRLF and a bare CR as an LF on either host" $
        assertEqual "hosts" [Right (VStr "a\nb\nc" emptyContext) | _ <- hosts] [evalNixBytesOn host "\"a\r\nb\rc\"" | host <- hosts],
      runTest "on Windows a backslash before a CRLF in a double-quoted string escapes the LF" $
        windowsReads "crlf" "\"a\\\r\nb\"" "a\nb",
      runTest "on a POSIX host an indented string keeps each CR" $
        assertEqual "crlf" (Right (VStr "a\r\nb\r\n" emptyContext)) (evalNixBytesOn PosixHost "''\n  a\r\n  b\r\n''")
          `andThen` assertEqual "cr" (Right (VStr "a\r  b\r" emptyContext)) (evalNixBytesOn PosixHost "''\n  a\r  b\r''")
          `andThen` assertEqual "opener" (Right (VStr "\r\nabc" emptyContext)) (evalNixBytesOn PosixHost "''\r\nabc''"),
      runTest "on Windows an error after CRLF lines is where it is after the LF copy's lines" $
        assertEqual "crlf" (Right (3, 7, "unexpected ';'")) (errorAt <$> syntaxErrorOfBytesOn WindowsHost "{\r\n  a = 1;\r\n  b = ;\r\n}\r\n")
          `andThen` assertEqual "lf" (Right (3, 7, "unexpected ';'")) (errorAt <$> syntaxErrorOfBytesOn WindowsHost "{\n  a = 1;\n  b = ;\n}\n")
          `andThen` assertEqual "bare cr" (Right (3, 7, "unexpected ';'")) (errorAt <$> syntaxErrorOfBytesOn WindowsHost "{\r  a = 1;\r  b = ;\r}\r")
          `andThen` assertEqual "after an indented string" (Right (4, 3, "unexpected ';'")) (errorAt <$> syntaxErrorOfBytesOn WindowsHost "''\r\n  a\r\n''\r\n+ ;")
          `andThen` assertEqual "lf copy after an indented string" (Right (4, 3, "unexpected ';'")) (errorAt <$> syntaxErrorOfBytesOn WindowsHost "''\n  a\n''\n+ ;"),
      -- The source an error holds is the one its position is in.
      runTest "on Windows an error in a source's tokens or variables holds the source's LF copy, and elsewhere the source as it was" $
        assertEqual "syntax error" (Right "1 +\n;\n") (carriedSourceOn WindowsHost "1 +\r\n;\r\n")
          `andThen` assertEqual "undefined variable" (Right "x\n+ 1\n") (carriedSourceOn WindowsHost "x\r\n+ 1\r\n")
          `andThen` assertEqual "posix" (Right "1 +\r\n;\r\n") (carriedSourceOn PosixHost "1 +\r\n;\r\n"),
      runTestM "on Windows a source parses as its LF copy does on any other system" $
        quickCheckPasses $
          QC.forAll genLineEndingSource $ \pieces ->
            parsedOn WindowsHost (renderSource pieces) QC.=== parsedOn PosixHost (renderSource (map withLf pieces)),
      runTestM "a source read as LF is its bytes with each CRLF and each bare CR made one LF" $
        quickCheckPasses $
          QC.forAllShrink genLineEndingBytes shrinkBytes $ \bytes ->
            lfLineEndings bytes QC.=== BS.pack (lfByByte (BS.unpack bytes)),
      -- A line ends at an LF, at a CRLF taken whole and at a bare CR, which
      -- is how the lexer counts the lines of a position.
      runTestM "a source read as LF has one LF for each line ending it had" $
        quickCheckPasses $
          QC.forAllShrink genLineEndingBytes shrinkBytes $ \bytes ->
            let ends = lineEndsIn bytes
             in QC.conjoin
                  [ BS.count lineFeed (lfLineEndings bytes) QC.=== ends,
                    fst (positionAfter bytes) QC.=== ends + 1
                  ],
      runTestM "a source's tokens stand on the same lines whichever line endings it uses" $
        quickCheckPasses $
          QC.forAll genLineEndingSource $ \pieces ->
            case tokensOutsideStrings (renderSource (map withLf pieces)) of
              Left err -> QC.counterexample (show err) False
              Right expected -> tokensOutsideStrings (renderSource pieces) QC.=== Right expected,
      -- What an error prints under a position (printCodeLines in error.cc
      -- at 2.36.0): the lines around it, numbered in five columns, and a
      -- caret under its column.
      runTest "the lines under a position are the one before, its own with a caret, and the one after" $
        assertEqual "middle" ["     1| a", "     2| bc", "      |  ^", "     3| d"] (codeLines (testPos 2 2) "a\nbc\nd")
          `andThen` assertEqual "first" ["     1| x", "      | ^"] (codeLines (testPos 1 1) "x")
          `andThen` assertEqual "last, after a line ending" ["     1| a", "      | ^", "     2| "] (codeLines (testPos 1 1) "a\n")
          `andThen` assertEqual "a CRLF and a bare CR" ["     1| a", "     2| b", "      | ^", "     3| c"] (codeLines (testPos 2 1) "a\r\nb\rc")
          `andThen` assertEqual "an LF before a CR" ["     2| ", "     3| b", "      | ^"] (codeLines (testPos 3 1) "a\n\rb")
          `andThen` assertEqual "a wide number" ["    99| ", "   100| x", "      | ^"] (codeLines (testPos 100 1) (BS.replicate 99 10 <> "x"))
          `andThen` assertEqual "no source" [] (codeLines (testPos 1 1) "")
          `andThen` assertEqual "a number past five columns" [" 99999| ", " 100000| x", "      | ^"] (codeLines (testPos 100000 1) (BS.replicate 99999 10 <> "x"))
          `andThen` assertEqual "a byte that is not UTF-8" ["     1| \xFFFD x", "      |   ^"] (codeLines (testPos 1 3) "\xff x"),
      runTestM "the line printed under a position is the line the lexer counts it on" $
        quickCheckPasses $
          QC.forAll genLineEndingSource $ \pieces ->
            let source = renderSource pieces
             in case tokenize "<test>" source of
                  Left err -> QC.counterexample (show err) False
                  Right toks -> QC.conjoin [printedAt source (locLine tok) (locCol tok) | tok <- toks, locToken tok == TokIdent "x"]
    ]
  where
    -- The position's line is printed with x at its column, the caret under
    -- it.  The column counts bytes, so the line is compared as its bytes.
    printedAt source line column =
      let numbered = " " <> T.justifyRight lineNumberWidth ' ' (T.pack (show line)) <> "| "
       in case break (numbered `T.isPrefixOf`) (codeLines (testPos line column) source) of
            (_, printed : caret : _) ->
              QC.counterexample (show (printed, caret)) $
                BS.take 1 (BS.drop (column - 1) (TE.encodeUtf8 (T.drop (T.length numbered) printed))) == "x"
                  && caret == " " <> T.replicate lineNumberWidth " " <> "|" <> T.replicate column " " <> "^"
            other -> QC.counterexample (show other) False
    -- A string's content is not compared: an indented string keeps its
    -- CRs, and the content after an opener starts on the opening line
    -- unless an LF ends it.
    tokensOutsideStrings source = do
      toks <- tokenize "<test>" source
      pure [(locToken tok, locLine tok, locCol tok) | tok <- toks, not (isStringContent (locToken tok))]
    isStringContent (TokStringLit _) = True
    isStringContent (TokStringEsc _) = True
    isStringContent _ = False
    withLf (SourceLineEnding _) = SourceLineEnding Lf
    withLf piece = piece

-- | Bytes from an alphabet of a CR, an LF, a letter and a space, so that
-- line endings are common, and a CR is often followed by an LF or by
-- another CR.
genLineEndingBytes :: QC.Gen BS.ByteString
genLineEndingBytes = BS8.pack <$> QC.listOf (QC.elements ['\r', '\n', 'a', ' '])

-- | Smaller byte strings to try when a property fails: the same bytes with
-- some left out.
shrinkBytes :: BS.ByteString -> [BS.ByteString]
shrinkBytes = map BS.pack . QC.shrinkList (const []) . BS.unpack

-- | What 'lfLineEndings' gives, one byte at a time: each CRLF and each bare
-- CR one LF, and every other byte as it is.
lfByByte :: [Word8] -> [Word8]
lfByByte bytes = case bytes of
  byte : next : rest | byte == carriageReturn && next == lineFeed -> lineFeed : lfByByte rest
  byte : rest | byte == carriageReturn -> lineFeed : lfByByte rest
  byte : rest -> byte : lfByByte rest
  [] -> []

-- | How many line endings a source has, as its positions count them: an
-- LF, and a CR that no LF follows, so a CRLF is one.
lineEndsIn :: BS.ByteString -> Int
lineEndsIn source = length (filter endsLine (zip bytes (map Just (drop 1 bytes) ++ [Nothing])))
  where
    bytes = BS.unpack source
    endsLine (byte, next) = byte == lineFeed || (byte == carriageReturn && next /= Just lineFeed)

-- | The bytes a CR and an LF are.
carriageReturn, lineFeed :: Word8
carriageReturn = 0x0D
lineFeed = 0x0A

-- | A line ending of the kind upstream's position table splits at.
data LineEnding = Lf | CrLf | Cr
  deriving (Show)

-- | A piece of a generated source: bytes, or a line ending.
data SourcePiece = SourceBytes !BS.ByteString | SourceLineEnding !LineEnding
  deriving (Show)

-- | The bytes of a generated source.
renderSource :: [SourcePiece] -> BS.ByteString
renderSource = BS.concat . map pieceBytes
  where
    pieceBytes (SourceBytes bytes) = bytes
    pieceBytes (SourceLineEnding Lf) = "\n"
    pieceBytes (SourceLineEnding CrLf) = "\r\n"
    pieceBytes (SourceLineEnding Cr) = "\r"

-- | Sources whose line endings sit wherever the lexer can meet one:
-- between tokens, at a line comment's end, in a block comment, in a
-- double-quoted and an indented string, after an indented string's
-- opener, and escaped in either string.  Each fragment ends at a space,
-- so no two fragments run together into another token, and a byte other
-- than LF follows each line ending, so no bare CR and the LF after it
-- read as one CRLF.
genLineEndingSource :: QC.Gen [SourcePiece]
genLineEndingSource = concat <$> QC.listOf (QC.oneof (map sequence fragments))
  where
    ending = SourceLineEnding <$> QC.elements [Lf, CrLf, Cr]
    bytes = pure . SourceBytes
    fragments =
      [ [bytes "x "],
        [bytes "1 "],
        [bytes "+ "],
        [bytes "\"\195\169\" "],
        [ending, bytes " "],
        [bytes "# c", ending, bytes " "],
        [bytes "/* c", ending, bytes "c */ "],
        [bytes "\"s", ending, bytes "s\" "],
        [bytes "\"\\", ending, bytes "\" "],
        [bytes "''", ending, bytes "s'' "],
        [bytes "''s", ending, bytes "s'' "],
        [bytes "''s''\\", ending, bytes "'' "]
      ]

-- ---------------------------------------------------------------------------
-- Tests: Path tokens
-- ---------------------------------------------------------------------------

-- | The text of a path with an interpolation is the tokens upstream's
-- lexer cuts it into (the PATH, PATH_SEG and PATH_CHAR patterns of
-- lexer.l, of which its INPATH rule takes the longest match): the head
-- piece is the first, and each one after it is a part of its own, which
-- is what upstream's grammar reads.  A path that ends in a slash is
-- refused where upstream's INPATH_SLASH state refuses it.  Every
-- expectation is what nix-instantiate 2.36.0 gives.  The rows marked
-- coverage hold however the text is cut.
testPathTokens :: IO [Bool]
testPathTokens = do
  putStrLn "parser/path-tokens"
  let quickCheckPasses property = do
        result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} property
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))
  sequence
    [ cut "a slash after the head's own is a token" "./a//${b}" [start "./a/", text "/", interpolated "b"],
      cut "text is cut at a slash that no name follows" "./a/${b}//c" [start "./a/", interpolated "b", text "/", text "/c"],
      cut "two slashes between interpolations are two tokens" "./${a}//${b}" [start "./", interpolated "a", text "/", text "/", interpolated "b"],
      cut "a name and its slash are a token where a slash follows" "./${a}b//c" [start "./", interpolated "a", text "b/", text "/c"],
      cut "a home path's head is cut as any other" "~/a//${b}" [start "~/a/", text "/", interpolated "b"],
      -- Coverage.
      cut "a head takes the slash after its last name" "./a/${b}" [start "./a/", interpolated "b"],
      cut "a head of one name and its slash" "./${b}" [start "./", interpolated "b"],
      cut "a head that ends in a name" "./a${b}" [start "./a", interpolated "b"],
      cut "names joined by slashes are one token" "./${a}/b/c/d${b}" [start "./", interpolated "a", text "/b/c/d", interpolated "b"],
      cut "a token takes the slash after its last name" "./${a}b/c/${b}" [start "./", interpolated "a", text "b/c/", interpolated "b"],
      cut "a name alone is a token" "./${a}bc" [start "./", interpolated "a", text "bc"],
      cut "a home path's head is its tilde and slash" "~/${a}" [start "~/", interpolated "a"],
      cut "an absolute path's head is its slash" "/${a}" [start "/", interpolated "a"],
      cut "an absolute path's head is cut as any other" "/a/b${c}/d" [start "/a/b", interpolated "c", text "/d"],
      runTestM "the text between two interpolations is cut where upstream's patterns cut it" $
        quickCheckPasses $
          QC.forAll genPathText $ \run ->
            pathTokens ("/a${x}" <> run <> "${x}")
              QC.=== Right (concat [start "/a", interpolated "x", concatMap text (upstreamPathTokens run), interpolated "x", [TokPathEnd]]),
      -- The text opens with a path of upstream's (@.\/a@), so the head
      -- is the longest match there too.
      runTestM "the text before the first interpolation is cut where upstream's patterns cut it" $
        quickCheckPasses $
          QC.forAll genPathText $ \run ->
            let (headPiece, rest) = splitAt 1 (upstreamPathTokens ("./a" <> run))
             in pathTokens ("./a" <> run <> "${x}")
                  QC.=== Right (concat [concatMap start headPiece, concatMap text rest, interpolated "x", [TokPathEnd]]),
      -- The tree holds a part for each token.
      runTest "a home path's tree holds each token after an interpolation" $
        assertParseIn ["b"] "tree" "~/a/${b}//c" (EPathStr "~/a/" [StrInterp (EVar (Just (testPos 1 7)) "b"), StrLit "/", StrLit "/c"]),
      runTest "a relative path's tree holds the token before its interpolation" $
        assertParseIn ["b"] "tree" "./a//${b}" (EPathStr (T.pack (testBaseDir </> "./a/")) [StrLit "/", StrInterp (EVar (Just (testPos 1 8)) "b")]),
      runTest "the tree holds each of several tokens after an interpolation" $
        assertParseIn ["b"] "tree" "/a/${b}///c" (EPathStr "/a/" [StrInterp (EVar (Just (testPos 1 6)) "b"), StrLit "/", StrLit "/", StrLit "/c"]),
      -- Coverage.
      runTest "an absolute path's tree holds names joined by slashes as one part" $
        assertParseIn ["b"] "tree" "/a/${b}/c/d" (EPathStr "/a/" [StrInterp (EVar (Just (testPos 1 6)) "b"), StrLit "/c/d"]),
      -- The error is at the character that ends the path, and at the
      -- path's last token where the input ends with the path.
      trailingSlash "a plain path a space ends" "./a/b/ " 7,
      trailingSlash "a plain path of two tokens the input ends with" "./a//" 5,
      trailingSlash "a plain path of two tokens a space ends" "./a// " 6,
      trailingSlash "a home path a space ends" "~/a/ x" 5,
      trailingSlash "text after an interpolation a space ends" "./a/${\"b\"}/c/ " 14,
      trailingSlash "text after an interpolation a bracket ends" "[ ./a/${\"b\"}/c/]" 16,
      trailingSlash "two tokens after an interpolation the input ends with" "./a/${\"b\"}///" 13,
      trailingSlash "two tokens after an interpolation a space ends" "./a/${\"b\"}/c// " 15,
      trailingSlash "a slash alone after an interpolation" "./${\"b\"}/ " 10,
      -- Coverage: the last token is the whole text after the path's
      -- start or its last interpolation.
      trailingSlash "a plain path the input ends with" "./a/b/" 1,
      trailingSlash "text after an interpolation the input ends with" "./a/${\"b\"}/c/" 11
    ]
  where
    pathTokens source = either (Left . peMessage) (Right . tokenTypes) (tokenize "<test>" (TE.encodeUtf8 source))
    cut label source expected =
      runTest label (assertEqual "tokens" (Right (concat expected <> [TokPathEnd])) (pathTokens source))
    start piece = [TokPathInterpStart piece]
    text piece = [TokPathLit piece]
    interpolated name = [TokInterpOpen, TokIdent name, TokInterpClose]
    errorAt err = (peLine err, peCol err, peMessage err)
    trailingSlash label source column =
      runTest (label <> " is refused for its slash") $
        assertEqual "error" (Right (1, column, "path has a trailing slash")) (errorAt <$> syntaxErrorOf source)

-- | Text of the characters a path is written in, slashes among them
-- often enough to stand side by side.
genPathText :: QC.Gen Text
genPathText = T.pack <$> QC.listOf (QC.frequency [(3, pure '/'), (4, QC.elements "ab.-+_1")])

-- | The tokens upstream's lexer cuts a path's text into, read off its
-- patterns as they are written (lexer.l): at each place the longest
-- start of the text that is a PATH (@{PATH_CHAR}*(\\\/{PATH_CHAR}+)+\\\/?@),
-- a PATH_SEG (@{PATH_CHAR}*\\\/@) or a run of PATH_CHAR.
upstreamPathTokens :: Text -> [Text]
upstreamPathTokens = unfoldr $ \rest ->
  (\token -> (token, T.drop (T.length token) rest)) <$> find matches (reverse (drop 1 (T.inits rest)))
  where
    matches candidate = isPath candidate || isSegment candidate || isName candidate
    isName candidate = not (T.null candidate) && T.all (/= '/') candidate
    isSegment candidate = maybe False (T.all (/= '/')) (T.stripSuffix "/" candidate)
    isPath candidate = case T.splitOn "/" (fromMaybe candidate (T.stripSuffix "/" candidate)) of
      _ : names@(_ : _) -> all isName names
      _ -> False

-- ---------------------------------------------------------------------------
-- Tests: Printed expressions
-- ---------------------------------------------------------------------------

-- | What 'shownExpr' makes of trees no failed assert prints here: the
-- head piece of an interpolated path, whose slash the piece as written
-- decides whatever path a host makes of it, and a tree the resolver has
-- rewritten.  What a failed assert says of a condition is in
-- "Test.Eval".
testShownExpr :: IO [Bool]
testShownExpr = do
  putStrLn "parser/shown-expr"
  sequence
    [ shown "a head piece that ends in a slash is its path and the slash" (EPathStr "./a/" interpolation) [ShownText "(", ShownPath "./a/", ShownText "/ + x)"],
      shown "a home path's head piece of a tilde and a slash too" (EPathStr "~/" interpolation) [ShownText "(", ShownPath "~/", ShownText "/ + x)"],
      shown "a head piece that ends in a name has no slash" (EPathStr "./a" interpolation) [ShownText "(", ShownPath "./a", ShownText " + x)"],
      -- Upstream puts the slash back on a piece longer than one
      -- character, so the root gains none.  Whatever a host makes of the
      -- root's path, a drive's root on Windows, the piece as written is
      -- that one character.
      shown "the root alone has no slash after it" (EPathStr "/" interpolation) [ShownText "(", ShownPath "/", ShownText " + x)"],
      shown "each part of a path's text is a string of its own" (EPathStr "/a/" [StrInterp (testVar "x"), StrLit "/", StrLit "/c"]) [ShownText "(", ShownPath "/a/", ShownText "/ + x + \"/\" + \"/c\")"],
      -- The parser prints a condition before the resolver rewrites it,
      -- and an assert in a rewritten tree still prints that.
      resolved "an assert in a resolved tree prints the condition the parser read" "x: assert x; x" "(x: assert x; (0, 0))",
      resolved "a variable bound to a slot prints as the slot" "x: y: [ x y ]" "(x: (y: [ ((1, 0)) ((0, 0)) ]))",
      resolved "a variable left to a with prints by its name" "s: with s; a" "(s: (with (0, 0); a))",
      resolved "the constants print as their names" "[ true false null ]" "[ (true) (false) (null) ]",
      runTest "an assert holds the paths of its condition as written, a relative one joined to the base directory" $
        assertRight "parse" (parsedExpr <$> parseResult (parseNix PosixHost testBaseDir testOrigin "assert ./a/${\"b\"} == ~/c; 1")) $ \case
          EAssert parts _ _ ->
            assertEqual
              "parts"
              [ShownText "((", ShownPath (T.pack (testBaseDir </> "./a/")), ShownText "/ + \"b\") == ", ShownPath "~/c", ShownText ")"]
              parts
          other -> Fail ("expected an assert, got " <> T.pack (show other)),
      -- Each name a select's path computes, as the parser read it, which
      -- the resolver rewrites.
      runTest "a select holds each name its path computes as it prints, in the path's order" $
        assertRight "parse" (parsedExpr <$> parseResult (parseNix PosixHost testBaseDir testOrigin "x: { }.${x}.b.\"c${x}\".${\"d\"}")) $ \case
          ELambda _ _ (ESelect _ path _) _ -> assertEqual "names" [[ShownText "x"], [ShownText "(\"c\" + x)"]] [parts | DynamicSegment parts _ <- path]
          other -> Fail ("expected a function of a select, got " <> T.pack (show other))
    ]
  where
    interpolation = [StrInterp (testVar "x")]
    shown label expr expected = runTest label (assertEqual "parts" expected (shownExpr expr))
    resolved label source expected =
      runTest label $
        assertRight "parse" (parsedExpr <$> parseResult (parseNix PosixHost testBaseDir testOrigin (TE.encodeUtf8 source))) $ \expr ->
          assertEqual "parts" [ShownText expected] (shownExpr expr)

-- ---------------------------------------------------------------------------
-- Tests: Parser expressions
-- ---------------------------------------------------------------------------

testParserExprs :: IO [Bool]
testParserExprs = do
  putStrLn "parser/exprs"
  sequence
    [ -- Atoms
      runTest "parse int" $
        assertParse "int" "42" (ELit (NixInt 42)),
      runTest "parse float" $
        assertParse "float" "3.14" (ELit (NixFloat 3.14)),
      runTest "parse true" $
        assertParse "true" "true" (ELit (NixBool True)),
      runTest "parse false" $
        assertParse "false" "false" (ELit (NixBool False)),
      runTest "parse null" $
        assertParse "null" "null" (ELit NixNull),
      runTest "parse var" $
        assertParseIn ["x"] "var" "x" (EVar (Just (testPos 1 1)) "x"),
      runTest "parse empty string" $
        assertParse "empty string" "\"\"" (EStr []),
      runTest "parse string literal" $
        assertParse "string" "\"hello\"" (EStr [StrLit "hello"]),
      runTest "parse string interpolation" $
        assertParseIn
          ["name"]
          "interp"
          "\"hello ${name}\""
          (EStr [StrLit "hello ", StrInterp (EVar (Just (testPos 1 10)) "name")]),
      runTest "parse nested string interpolation" $
        assertParse
          "nested interp"
          "\"${\"inner\"}\""
          (EStr [StrInterp (EStr [StrLit "inner"])]),
      -- Arithmetic
      runTest "parse add" $
        assertParse "add" "1 + 2" (EBinary OpAdd (ELit (NixInt 1)) (ELit (NixInt 2))),
      runTest "parse sub" $
        assertParse "sub" "3 - 1" (EBinary OpSub (ELit (NixInt 3)) (ELit (NixInt 1))),
      runTest "parse mul" $
        assertParse "mul" "2 * 3" (EBinary OpMul (ELit (NixInt 2)) (ELit (NixInt 3))),
      runTest "parse left-assoc add" $
        assertParse
          "left-assoc"
          "1 + 2 + 3"
          (EBinary OpAdd (EBinary OpAdd (ELit (NixInt 1)) (ELit (NixInt 2))) (ELit (NixInt 3))),
      runTest "parse precedence mul over add" $
        assertParse
          "precedence"
          "1 + 2 * 3"
          (EBinary OpAdd (ELit (NixInt 1)) (EBinary OpMul (ELit (NixInt 2)) (ELit (NixInt 3)))),
      -- Unary
      runTest "parse negation" $
        assertParse "negate" "-1" (EUnary OpNegate (ELit (NixInt 1))),
      runTest "parse logical not" $
        assertParse "not" "!true" (EUnary OpNot (ELit (NixBool True))),
      -- Non-associative
      runTest "parse eq" $
        assertParse "eq" "1 == 2" (EBinary OpEq (ELit (NixInt 1)) (ELit (NixInt 2))),
      runTest "parse lt" $
        assertParse "lt" "1 < 2" (EBinary OpLt (ELit (NixInt 1)) (ELit (NixInt 2))),
      -- Upstream's parser makes -, *, /, negation and the comparisons
      -- calls of builtins read as variables (parser.y): where a scope binds
      -- the name, the operator is the call of the binding, and otherwise
      -- the operator, which a with does not change.
      runTest "an operator whose builtin a let binds is the call of the binding" $
        assertParse
          "let-bound sub"
          "let __sub = 1; in 2 - 3"
          (ELet [NamedBinding (testPos 1 5) (StaticKey "__sub") (ELit (NixInt 1))] (EApp (EApp (EResolvedVar 0 0) (ELit (NixInt 2))) (ELit (NixInt 3))) NoCaptureInfo),
      runTest "a negation whose builtin a scope binds is the call of the binding from 0" $
        assertParseIn ["__sub"] "scoped negate" "-1" (EApp (EApp (EVar Nothing "__sub") (ELit (NixInt 0))) (ELit (NixInt 1))),
      runTest "a comparison whose builtin a scope binds passes the operands in the call's order" $
        assertParseIn ["__lessThan"] "scoped greater" "1 > 2" (EApp (EApp (EVar Nothing "__lessThan") (ELit (NixInt 2))) (ELit (NixInt 1)))
          `andThen` assertParseIn ["__lessThan"] "scoped at most" "1 <= 2" (EUnary OpNot (EApp (EApp (EVar Nothing "__lessThan") (ELit (NixInt 2))) (ELit (NixInt 1))))
          `andThen` assertParseIn ["__lessThan"] "scoped at least" "1 >= 2" (EUnary OpNot (EApp (EApp (EVar Nothing "__lessThan") (ELit (NixInt 1))) (ELit (NixInt 2)))),
      runTest "an operator under a with binding its builtin stays the operator" $
        assertParse
          "with sub"
          "with { __sub = 1; }; 2 - 3"
          (EWith (EAttrs False [NamedBinding (testPos 1 8) (StaticKey "__sub") (ELit (NixInt 1))] NoCaptureInfo) (EBinary OpSub (ELit (NixInt 2)) (ELit (NixInt 3)))),
      -- Right-associative
      runTest "parse implication" $
        assertParseIn
          ["a", "b", "c"]
          "impl"
          "a -> b -> c"
          (EBinary OpImpl (EVar (Just (testPos 1 1)) "a") (EBinary OpImpl (EVar (Just (testPos 1 6)) "b") (EVar (Just (testPos 1 11)) "c"))),
      runTest "parse concat right" $
        assertParseIn
          ["a", "b", "c"]
          "concat"
          "a ++ b ++ c"
          (EBinary OpConcat (EVar (Just (testPos 1 1)) "a") (EBinary OpConcat (EVar (Just (testPos 1 6)) "b") (EVar (Just (testPos 1 11)) "c"))),
      runTest "parse update right" $
        assertParseIn
          ["a", "b", "c"]
          "update"
          "a // b // c"
          (EBinary OpUpdate (EVar (Just (testPos 1 1)) "a") (EBinary OpUpdate (EVar (Just (testPos 1 6)) "b") (EVar (Just (testPos 1 11)) "c"))),
      -- Upstream's grammar binds -, then ?, then ++ tighter than * and +.
      runTest "negation binds tighter than ?" $
        assertParseIn ["a"] "negate over has-attr" "-a ? b" (EHasAttr (EUnary OpNegate (EVar (Just (testPos 1 2)) "a")) [StaticKey "b"]),
      runTest "negation's operand is an application" $
        assertParseIn ["f", "x"] "negate an application" "-f x ? y" (EHasAttr (EUnary OpNegate (EApp (EVar (Just (testPos 1 2)) "f") (EVar (Just (testPos 1 4)) "x"))) [StaticKey "y"]),
      runTest "? binds tighter than ++" $
        assertParseIn ["a", "b"] "has-attr over concat" "a ++ b ? c" (EBinary OpConcat (EVar (Just (testPos 1 1)) "a") (EHasAttr (EVar (Just (testPos 1 6)) "b") [StaticKey "c"])),
      runTest "++ binds tighter than * and +" $
        assertParseIn
          ["a", "b", "c", "d"]
          "concat over arithmetic"
          "a * b ++ c + d"
          (EBinary OpAdd (EBinary OpMul (EVar (Just (testPos 1 1)) "a") (EBinary OpConcat (EVar (Just (testPos 1 5)) "b") (EVar (Just (testPos 1 10)) "c"))) (EVar (Just (testPos 1 14)) "d")),
      -- A prefix operator's operand runs to the end of the operators
      -- tighter than it, wherever the prefix operator stands.
      runTest "! as the operand of a tighter operator takes in the operators tighter than !" $
        assertParseIn
          ["a", "b", "c"]
          "not under add"
          "a + !b + c"
          (EBinary OpAdd (EVar (Just (testPos 1 1)) "a") (EUnary OpNot (EBinary OpAdd (EVar (Just (testPos 1 6)) "b") (EVar (Just (testPos 1 10)) "c")))),
      runTest "! binds tighter than //" $
        assertParseIn ["a", "b"] "not over update" "!a // b" (EBinary OpUpdate (EUnary OpNot (EVar (Just (testPos 1 2)) "a")) (EVar (Just (testPos 1 7)) "b")),
      runTest "negation of ! takes in what ! takes in" $
        assertParseIn ["a", "b"] "negate a not" "-!a + b" (EUnary OpNegate (EUnary OpNot (EBinary OpAdd (EVar (Just (testPos 1 3)) "a") (EVar (Just (testPos 1 7)) "b")))),
      runTest "operators that group neither way do not chain" $
        foldr
          andThen
          Pass
          [assertParseFail source source | source <- ["1 == 2 == 3", "1 == 2 != 3", "1 < 2 > 3", "1 == 2 < 3 == 4"]],
      runTest "a second ? applies to the first's whole" $
        assertParseIn ["a"] "has-attr twice" "a ? b ? c" (EHasAttr (EHasAttr (EVar (Just (testPos 1 1)) "a") [StaticKey "b"]) [StaticKey "c"]),
      runTest "a negated number has no attribute, as upstream reads -5 ? a" $
        assertEval "negate has-attr" "-5 ? a" (VBool False),
      runTest "! under a tighter operator parses, and an unforced binding of it never fails" $
        assertEval "not under add, unforced" "let x = 1 + !true; in 2" (VInt 2),
      -- Lambda
      -- After variable resolution, lambda-bound vars become EResolvedVar.
      -- FormalName "x" maps to slot 0; FormalSet [a,b] maps to a=0, b=1;
      -- FormalNamedSet "args" [a] maps to args=0, a=1.
      runTest "parse simple lambda" $
        assertParse "lambda" "x: x" (ELambda (testPos 1 1) (FormalName "x") (EResolvedVar 0 0) NoCaptureInfo),
      runTest "parse set pattern lambda" $
        assertParse
          "set pattern"
          "{ a, b }: a"
          ( ELambda
              (testPos 1 1)
              (FormalSet [Formal (testPos 1 3) "a" Nothing, Formal (testPos 1 6) "b" Nothing] False)
              (EResolvedVar 0 0)
              NoCaptureInfo
          ),
      runTest "parse set pattern with defaults" $
        assertParse
          "defaults"
          "{ a ? 1 }: a"
          ( ELambda
              (testPos 1 1)
              (FormalSet [Formal (testPos 1 3) "a" (Just (ELit (NixInt 1)))] False)
              (EResolvedVar 0 0)
              NoCaptureInfo
          ),
      runTest "parse set pattern with ellipsis" $
        assertParse
          "ellipsis"
          "{ a, ... }: a"
          ( ELambda
              (testPos 1 1)
              (FormalSet [Formal (testPos 1 3) "a" Nothing] True)
              (EResolvedVar 0 0)
              NoCaptureInfo
          ),
      runTest "parse named set pattern (name@{...})" $
        assertParse
          "named set"
          "args@{ a }: a"
          ( ELambda
              (testPos 1 1)
              (FormalNamedSet "args" [Formal (testPos 1 8) "a" Nothing] False)
              (EResolvedVar 0 1)
              NoCaptureInfo
          ),
      runTest "parse named set pattern ({...}@name)" $
        assertParse
          "set@name"
          "{ a }@args: a"
          ( ELambda
              (testPos 1 1)
              (FormalNamedSet "args" [Formal (testPos 1 3) "a" Nothing] False)
              (EResolvedVar 0 1)
              NoCaptureInfo
          ),
      -- Application
      runTest "parse application" $
        assertParseIn ["f", "x"] "app" "f x" (EApp (EVar (Just (testPos 1 1)) "f") (EVar (Just (testPos 1 3)) "x")),
      runTest "parse left-assoc application" $
        assertParseIn ["f", "x", "y"] "app left" "f x y" (EApp (EApp (EVar (Just (testPos 1 1)) "f") (EVar (Just (testPos 1 3)) "x")) (EVar (Just (testPos 1 5)) "y")),
      runTest "parse application with parens" $
        assertParseIn
          ["f"]
          "app parens"
          "f (1 + 2)"
          (EApp (EVar (Just (testPos 1 1)) "f") (EBinary OpAdd (ELit (NixInt 1)) (ELit (NixInt 2)))),
      -- Select
      runTest "parse select" $
        assertParseIn ["a"] "select" "a.b" (ESelect (EVar (Just (testPos 1 1)) "a") [StaticSegment "b"] Nothing),
      runTest "parse nested select" $
        assertParseIn
          ["a"]
          "nested select"
          "a.b.c"
          (ESelect (EVar (Just (testPos 1 1)) "a") [StaticSegment "b", StaticSegment "c"] Nothing),
      runTest "parse select or default" $
        assertParseIn
          ["a"]
          "select or"
          "a.b or 1"
          (ESelect (EVar (Just (testPos 1 1)) "a") [StaticSegment "b"] (Just (ELit (NixInt 1)))),
      runTest "parse has-attr" $
        assertParseIn ["a"] "has-attr" "a ? b" (EHasAttr (EVar (Just (testPos 1 1)) "a") [StaticKey "b"]),
      -- Attr sets
      runTest "parse empty attrs" $
        assertParse "empty attrs" "{ }" (EAttrs False [] NoCaptureInfo),
      runTest "parse attrs with binding" $
        assertParse
          "attrs"
          "{ a = 1; }"
          (EAttrs False [NamedBinding (testPos 1 3) (StaticKey "a") (ELit (NixInt 1))] NoCaptureInfo),
      runTest "parse rec attrs" $
        assertParse
          "rec attrs"
          "rec { a = 1; }"
          (EAttrs True [NamedBinding (testPos 1 7) (StaticKey "a") (ELit (NixInt 1))] NoCaptureInfo),
      -- inherit x y; is one binding per name, each holding the variable it
      -- copies, which resolution binds like any other variable.
      runTest "parse inherit" $
        assertParseIn
          ["x", "y"]
          "inherit"
          "{ inherit x y; }"
          (EAttrs False [Inherit (testPos 1 11) "x" (EVar (Just (testPos 1 11)) "x"), Inherit (testPos 1 13) "y" (EVar (Just (testPos 1 13)) "y")] NoCaptureInfo),
      runTest "parse inherit from" $
        assertParseIn
          ["a"]
          "inherit from"
          "{ inherit (a) x; }"
          (EAttrs False [InheritFrom (EVar (Just (testPos 1 12)) "a") [InheritedName (testPos 1 15) "x"]] NoCaptureInfo),
      -- Let/if/with/assert
      runTest "parse let" $
        assertParse
          "let"
          "let x = 1; in x"
          (ELet [NamedBinding (testPos 1 5) (StaticKey "x") (ELit (NixInt 1))] (EResolvedVar 0 0) NoCaptureInfo),
      -- The legacy let is the select of body from the recursive set of its
      -- bindings (the LET '{' binds '}' rule of expr_simple in parser.y),
      -- so it parses to the tree that select parses to, a binding reading
      -- its sibling as a recursive set's does.
      runTest "parse a legacy let" $
        assertParse
          "legacy let"
          "let { body = x; x = 1; }"
          (ESelect (EAttrs True [NamedBinding (testPos 1 7) (StaticKey "body") (EResolvedVar 0 1), NamedBinding (testPos 1 17) (StaticKey "x") (ELit (NixInt 1))] NoCaptureInfo) [StaticSegment "body"] Nothing),
      runTest "parse if-then-else" $
        assertParse
          "if"
          "if true then 1 else 2"
          (EIf (ELit (NixBool True)) (ELit (NixInt 1)) (ELit (NixInt 2))),
      runTest "parse with" $
        assertParseIn
          ["a"]
          "with"
          "with a; b"
          (EWith (EVar (Just (testPos 1 6)) "a") (EWithVar "b")),
      runTest "parse assert" $
        assertParse
          "assert"
          "assert true; 1"
          (assertion (ELit (NixBool True)) (ELit (NixInt 1))),
      -- Each is a whole expression (expr_function and expr_if in
      -- parser.y): what a parenthesis, an interpolation, a binding's value,
      -- a formal's default, an inherit's source, a dynamic name, a
      -- function's body and each part of the four read.
      runTest "let, if, with and assert are read wherever a whole expression goes" $
        assertEval
          "places"
          "[ ((if true then 1 else 2) + 1) ((x: x) (let x = 2; in x)) [ (with { x = 3; }; x) ] \"${assert true; \"4\"}\" { a = let x = 5; in x; }.a (({ a ? with { x = 6; }; x }: a) { }) (let inherit (if true then { a = 7; } else { }) a; in a) { ${if true then \"a\" else \"b\"} = 8; }.a ((x: assert x; 9) true) (if let a = true; in a then with { }; 10 else 0) (let a = let b = 11; in b; in a) (with with { }; { x = 12; }; x) (assert assert true; true; 13) ] == [ 2 2 [ 3 ] \"4\" 5 6 7 8 9 10 11 12 13 ]"
          (VBool True),
      -- A brace after let opens the legacy let, a simple expression, so a
      -- whole expression that starts with one goes on to the operators
      -- after it.
      runTest "a whole expression that starts with a legacy let goes on to its operators" $
        assertEval "top" "let { body = 1; } + 1" (VInt 2)
          `andThen` assertEval "inside" "[ (let { body = 1; } * 3) (let { body = { a = 4; }; }.a) (!let { body = false; }) ] == [ 3 4 true ]" (VBool True),
      -- Lists
      runTest "parse empty list" $
        assertParse "empty list" "[ ]" (EList []),
      runTest "parse list elements" $
        assertParse
          "list"
          "[ 1 2 3 ]"
          (EList [ELit (NixInt 1), ELit (NixInt 2), ELit (NixInt 3)]),
      -- Parens
      runTest "parse parens" $
        assertParse "parens" "(42)" (ELit (NixInt 42)),
      -- or after a simple expression calls it with the variable or, which
      -- is at the expression's position (the expr_simple OR_KW rule of
      -- expr_select in parser.y).  The rule takes the one simple
      -- expression before the or, so in an application that is the
      -- argument, not the application.
      runTest "or after a simple expression calls it with the variable or" $
        assertParseIn ["f", "or"] "call" "f or" (EApp (varAt 1 "f") (varAt 1 "or")),
      runTest "or after an argument calls the argument" $
        assertParseIn ["f", "a", "or"] "last" "f a or" (EApp (varAt 1 "f") (EApp (varAt 3 "a") (varAt 3 "or")))
          `andThen` assertParseIn ["f", "a", "b", "or"] "between" "f a or b" (EApp (EApp (varAt 1 "f") (EApp (varAt 3 "a") (varAt 3 "or"))) (varAt 8 "b")),
      runTest "or after the function calls the function, and the call takes the arguments" $
        assertParseIn ["f", "a", "or"] "function" "f or a" (EApp (EApp (varAt 1 "f") (varAt 1 "or")) (varAt 6 "a")),
      runTest "or after an element of a list calls the element" $
        assertParseIn ["f", "or"] "element" "[ f or 1 ]" (EList [EApp (varAt 3 "f") (varAt 3 "or"), ELit (NixInt 1)]),
      runTest "or after a parenthesis calls what it holds, at the parenthesis" $
        assertParseIn ["f", "a", "or"] "parenthesis" "(f a) or" (EApp (EApp (varAt 2 "f") (varAt 4 "a")) (varAt 1 "or")),
      -- The default of a select is an expr_select itself: a select with
      -- its own default, or a simple expression called with or.
      runTest "the default of a select is a select or a call with or" $
        assertParseIn ["s", "t"] "select" "s.a or t.b or 1" (ESelect (varAt 1 "s") [StaticSegment "a"] (Just (ESelect (varAt 8 "t") [StaticSegment "b"] (Just (ELit (NixInt 1))))))
          `andThen` assertParseIn ["s", "f", "or"] "call" "s.a or f or" (ESelect (varAt 1 "s") [StaticSegment "a"] (Just (EApp (varAt 8 "f") (varAt 8 "or")))),
      -- 'or' as attr key
      runTest "or as attr key" $
        assertParse
          "or attr key"
          "{ or = 1; }"
          (EAttrs False [NamedBinding (testPos 1 3) (StaticKey "or") (ELit (NixInt 1))] NoCaptureInfo)
    ]
  where
    varAt column = EVar (Just (testPos 1 column))

-- ---------------------------------------------------------------------------
-- Tests: Parser errors
-- ---------------------------------------------------------------------------

testParserErrors :: IO [Bool]
testParserErrors = do
  putStrLn "parser/errors"
  sequence
    [ runTest "empty input" $
        assertLeft "empty" (parseResult (parseNix PosixHost testBaseDir testOrigin "")),
      -- A duplicate is refused at its second definition, naming the
      -- attribute's whole path and its first definition, as upstream's
      -- dupAttr (parser-state.hh).
      runTest "a duplicate attribute is refused at its second definition" $
        assertEqual "error" (Right (1, 10, "attribute 'b' " <> definedAt "1:3")) (errorAt <$> syntaxErrorOf "{ b = 1; b = 2; }"),
      runTest "a duplicate attribute path names the whole path" $
        assertEqual "error" (Right (1, 12, "attribute 'a.b' " <> definedAt "1:3")) (errorAt <$> syntaxErrorOf "{ a.b = 1; a.b = 2; }"),
      runTest "a duplicate inside merged sets names its path from the outer set" $
        assertEqual "error" (Right (1, 25, "attribute 'a.b' " <> definedAt "1:9")) (errorAt <$> syntaxErrorOf "{ a = { b = 1; }; a = { b = 2; }; }"),
      runTest "a path through a value that is not a set is refused at the path" $
        assertEqual "error" (Right (1, 10, "attribute 'a' " <> definedAt "1:3")) (errorAt <$> syntaxErrorOf "{ a = 1; a.b = 2; }"),
      runTest "an inherited name defined again is refused at the definition" $
        assertEqual "error" (Right (1, 14, "attribute 'b' " <> definedAt "1:11")) (errorAt <$> syntaxErrorOf "{ inherit b; b = 2; }"),
      runTest "a let binding defined twice is refused at its second definition" $
        assertEqual "error" (Right (1, 12, "attribute 'b' " <> definedAt "1:5")) (errorAt <$> syntaxErrorOf "let b = 1; b = 2; in b"),
      runTest "a legacy let's binding defined twice is refused at its second definition" $
        assertEqual "error" (Right (1, 17, "attribute 'body' " <> definedAt "1:7")) (errorAt <$> syntaxErrorOf "let { body = 1; body = 2; }"),
      runTest "a duplicate name that is not an identifier is quoted" $
        assertEqual "error" (Right (1, 16, "attribute '\"a b\".c' " <> definedAt "1:3")) (errorAt <$> syntaxErrorOf "{ \"a b\".c = 1; \"a b\".c = 2; }"),
      -- Each binding is checked as it is read, as upstream's rule adds it,
      -- so a duplicate is refused before a later one in a nested set and
      -- before a later dynamic name in a let.
      runTest "a duplicate is refused before a later duplicate in a nested set" $
        assertEqual "error" (Right (1, 10, "attribute 'a' " <> definedAt "1:3")) (errorAt <$> syntaxErrorOf "{ a = 1; a = 2; b = { c = 1; c = 2; }; }"),
      runTest "a duplicate is refused after an earlier dynamic name in a let, which the let refuses only once its body has parsed" $
        assertEqual "error" (Right (1, 29, "attribute 'a' " <> definedAt "1:22")) (errorAt <$> syntaxErrorOf "let ${\"x\" + \"\"} = 3; a = 1; a = 2; in a"),
      runTest "a duplicate is refused before a later syntax error" $
        assertEqual "error" (Right (1, 10, "attribute 'a' " <> definedAt "1:3")) (errorAt <$> syntaxErrorOf "{ a = 1; a = 2; b = ; }"),
      -- A merge reads the merged literal's names in the order they were
      -- first interned, as upstream's map of them is ordered, so the first
      -- of two duplicates there is the one interned first.
      runTest "a merge refuses the duplicate whose name was interned first" $
        assertEqual "error" (Right (1, 42, "attribute 'a.qq' " <> definedAt "1:9")) (errorAt <$> syntaxErrorOf "{ a = { qq = 1; pp = 1; }; a = { pp = 2; qq = 2; }; }")
          `andThen` assertEqual "error" (Right (1, 50, "attribute 'a.zz' " <> definedAt "1:25")) (errorAt <$> syntaxErrorOf "{ zz = 0; a = { qq = 1; zz = 1; }; a = { qq = 2; zz = 2; }; }"),
      -- The evaluator interns its startup names before it parses, so they
      -- come before every name a program interns.
      runTest "a merge refuses a duplicate named at startup before one the program names first" $
        assertEqual "name" (Right (1, 44, "attribute 'a.name' " <> definedAt "1:17")) (errorAt <$> syntaxErrorOf "{ a = { zz = 1; name = 1; }; a = { zz = 2; name = 2; }; }")
          `andThen` assertEqual "outPath" (Right (1, 47, "attribute 'a.outPath' " <> definedAt "1:17")) (errorAt <$> syntaxErrorOf "{ a = { zz = 1; outPath = 1; }; a = { zz = 2; outPath = 2; }; }")
          `andThen` assertEqual "map" (Right (1, 43, "attribute 'a.map' " <> definedAt "1:17")) (errorAt <$> syntaxErrorOf "{ a = { zz = 1; map = 1; }; a = { zz = 2; map = 2; }; }"),
      -- A merge reads an inherited name on its own, in its symbol's
      -- place, as it reads any other.
      runTest "a merge refuses the inherited name interned first, not the clause's first" $
        assertEqual "error" (Right (1, 47, "attribute 'a.p' " <> definedAt "1:9")) (errorAt <$> syntaxErrorOf "{ a = { p = 1; q = 1; }; a = { inherit ({}) q p; }; }")
          `andThen` assertEqual "error" (Right (1, 61, "attribute 'a.p' " <> definedAt "1:9")) (errorAt <$> syntaxErrorOf "{ a = { p = 1; q = 1; }; a = { inherit ({}) q; inherit ({}) p; }; }"),
      runTest "a let binding defined twice is refused before a later dynamic name" $
        assertEqual "error" (Right (1, 12, "attribute 'a' " <> definedAt "1:5")) (errorAt <$> syntaxErrorOf "let a = 1; a = 2; ${\"x\" + \"\"} = 3; in a"),
      -- A lambda's formals are checked once its body has parsed, so an
      -- error in the body, an inner lambda's among them, is the one
      -- reported.
      runTest "a lambda's formals are checked after its body" $
        assertEqual "set" (Right (1, 20, "attribute 'b' " <> definedAt "1:13")) (errorAt <$> syntaxErrorOf "{ a, a }: { b = 1; b = 2; }")
          `andThen` assertEqual "inner lambda" (Right (1, 16, duplicateFormal "b")) (errorAt <$> syntaxErrorOf "{ a, a }: { b, b }: 1"),
      -- Of the names written twice, the refused one is the name whose
      -- symbol stands first, at its second formal, whatever order the
      -- second formals come in.
      runTest "of two names written twice, the formal whose name was interned first is refused" $
        assertEqual "error" (Right (1, 15, duplicateFormal "zz")) (errorAt <$> syntaxErrorOf "{ zz, qq, qq, zz }: 1")
          `andThen` assertEqual "interned before the lambda" (Right (1, 30, duplicateFormal "qq")) (errorAt <$> syntaxErrorOf "let qq = 1; in { zz, qq, zz, qq }: 1")
          `andThen` assertEqual "named at startup" (Right (1, 12, duplicateFormal "map")) (errorAt <$> syntaxErrorOf "{ zz, map, map, zz }: 1"),
      runTest "an @-name that is also a formal is refused at the lambda" $
        assertEqual "after the set" (Right (1, 4, duplicateFormal "a")) (errorAt <$> syntaxErrorOf "x: { a }@a: a")
          `andThen` assertEqual "before the set" (Right (1, 4, duplicateFormal "a")) (errorAt <$> syntaxErrorOf "x: a@{ a }: a")
          `andThen` assertEqual "after a duplicate formal" (Right (1, 9, duplicateFormal "b")) (errorAt <$> syntaxErrorOf "{ a, b, b }@a: 1"),
      runTest "unclosed paren" $
        assertLeft "unclosed paren" (parseResult (parseNix PosixHost testBaseDir testOrigin "(1")),
      runTest "unclosed string" $
        assertLeft "unclosed string" (parseResult (parseNix PosixHost testBaseDir testOrigin "\"hello")),
      runTest "unclosed brace" $
        assertLeft "unclosed brace" (parseResult (parseNix PosixHost testBaseDir testOrigin "{ a = 1;")),
      runTest "missing semicolon" $
        assertLeft "missing semi" (parseResult (parseNix PosixHost testBaseDir testOrigin "{ a = 1 }")),
      runTest "unclosed bracket" $
        assertLeft "unclosed bracket" (parseResult (parseNix PosixHost testBaseDir testOrigin "[ 1 2")),
      runTest "unexpected token" $
        assertLeft "unexpected" (parseResult (parseNix PosixHost testBaseDir testOrigin ")")),
      -- Upstream's error printer puts the position on a line of its own
      -- under the message (error.cc).
      runTest "a syntax error renders as its message, then its position" $
        assertEqual
          "rendered"
          "expected ';' but got 'in'\nat /a/b.nix:1:11:"
          (renderParseError (ParseError "/a/b.nix" 1 11 "expected ';' but got 'in'")),
      -- Upstream follows a syntax error's position with the lines of source
      -- around it and a caret under its column, as it follows any position
      -- (printPosMaybe in error.cc at 2.36.0).
      runTest "a syntax error is reported with its position and the lines around it" $
        assertEqual "a later line" (Left "unexpected ';'\nat <test>:3:7:\n     2|   a = 1;\n     3|   b = ;\n      |       ^\n     4|   c = 3;") (reported "{\n  a = 1;\n  b = ;\n  c = 3;\n}\n")
          `andThen` assertEqual "the first line" (Left "unexpected ';'\nat <test>:1:7:\n     1| { a = ; }\n      |       ^") (reported "{ a = ; }")
          `andThen` assertEqual "lines ending in CRLF" (Left "unexpected ';'\nat <test>:3:7:\n     2|   a = 1;\n     3|   b = ;\n      |       ^\n     4| }") (reported "{\r\n  a = 1;\r\n  b = ;\r\n}\r\n")
          `andThen` assertEqual "a line with tabs" (Left "unexpected ';'\nat <test>:2:13:\n     1| {\n     2| \ta = 1;\tb = ;\n      |             ^\n     3| }") (reported "{\n\ta = 1;\tb = ;\n}\n"),
      runTest "a syntax error at the end of input is reported past the last character" $
        assertEqual "on the last line" (Left "unexpected end of input\nat <test>:1:4:\n     1| 1 +\n      |    ^") (reported "1 +")
          `andThen` assertEqual "after a final line ending" (Left "unexpected end of input\nat <test>:2:1:\n     1| 1 +\n     2| \n      | ^") (reported "1 +\n")
          `andThen` assertEqual "after blank lines" (Left "unexpected end of input\nat <test>:3:1:\n     2| \n     3| \n      | ^") (reported "\n\n")
          `andThen` assertEqual "in an empty source, which has no line" (Left "unexpected end of input\nat <test>:1:1:") (reported ""),
      runTest "a lexer's error is reported with the lines around it" $
        assertEqual "report" (Left "unterminated string\nat <test>:2:7:\n     1| 1 +\n     2| \"hello\n      |       ^") (reported "1 +\n\"hello"),
      -- Upstream refuses both while parsing, as errors with a position.
      runTest "a duplicate attribute and a duplicate formal are reported with the lines around them" $
        assertEqual "attribute" (Left "attribute 'a' already defined at \x00ABstring\x00BB:1:3\nat <test>:1:10:\n     1| { a = 1; a = 2; }\n      |          ^") (reported "{ a = 1; a = 2; }")
          `andThen` assertEqual "formal" (Left "duplicate formal function argument 'a'\nat <test>:1:6:\n     1| { a, a }: 1\n      |      ^") (reported "{ a, a }: 1"),
      -- A failure deep in a lambda body is reported where it happened:
      -- a parsed lambda header commits, instead of backtracking into
      -- the attr-set reading and reporting its early stumble (which would
      -- put a real error at line 410 of a nixpkgs file at line 2).
      runTest "deep formals-lambda body error reports its own line" $
        assertRight "deep body" (syntaxErrorOf "{ a, b }:\n{\n  x = 1;\n  y = (;\n}") $ \err ->
          assertEqual "error line" 4 (peLine err),
      runTest "simple-lambda body error reports its own line" $
        assertRight "simple body" (syntaxErrorOf "x:\n(;") $ \err ->
          assertEqual "error line" 2 (peLine err),
      -- The empty attr set is a successful PREFIX parse of "{ }: body",
      -- so without commitment the outer parser complained at the colon.
      runTest "empty-formals lambda body error reports its own line" $
        assertRight "empty formals body" (syntaxErrorOf "{ }:\n(;") $ \err ->
          assertEqual "error line" 2 (peLine err),
      -- When neither reading parses, the deeper failure wins: the
      -- malformed formal at column 7, not the attr-set branch's
      -- stumble over the first comma at column 4.
      runTest "a malformed formal beats the attr-set branch's earlier error" $
        assertRight "malformed formal" (syntaxErrorOf "{ a, b.c }: x") $ \err ->
          assertEqual "deeper than the attr-set stumble" True ((peLine err, peCol err) > (1, 4)),
      -- End-of-input failures carry no position and must rank as the
      -- furthest a branch can get.
      runTest "truncated lambda reports end of input" $
        assertRight "truncated lambda" (syntaxErrorOf "{ a, b }:") $ \err ->
          assertEqual "end of input" True ("end of input" `T.isInfixOf` peMessage err),
      -- Upstream's attribute name is an identifier or or (the attr rule of
      -- parser.y), so its grammar refuses any other keyword as one, at the
      -- keyword.
      runTest "a keyword other than or is no attribute name, refused where it stands" $
        let refusedAt source = (\err -> (peLine err, peCol err)) <$> syntaxErrorOf source
            cases keyword =
              [ ("{ a." <> keyword <> " = 1; }", (1, 5)),
                ("x." <> keyword, (1, 3)),
                ("x ? " <> keyword, (1, 5)),
                ("{ inherit " <> keyword <> "; }", (1, 11)),
                ("{ inherit (x) " <> keyword <> "; }", (1, 15))
              ]
                ++ [("{ " <> keyword <> " = 1; }", (1, 3)) | keyword /= "inherit"]
            sources = concatMap cases refusedAttrKeywords
         in assertEqual "positions" [(source, Right at) | (source, at) <- sources] [(source, refusedAt source) | (source, _) <- sources],
      runTest "or, true, false and null are attribute names" $
        assertEval "names" "let s = { or = 1; true = 2; false = 3; null = 4; }; in s.or + s.true + s.false + s.null" (VInt 10),
      runTest "or, true, false and null are inherited names" $
        assertEval "inherited" "let s = { inherit ({ or = 1; true = 2; false = 3; null = 4; }) or true false null; }; in s.or + s.true + s.false + s.null" (VInt 10),
      -- or is no identifier (OR_KW in lexer.l), and upstream's grammar
      -- reads it as an attribute name, before the default of a select and
      -- after a simple expression, nowhere else: it is no expression, no
      -- argument's or formal's name, and nothing follows a call with or
      -- but what follows any expr_select.
      runTest "or is refused where upstream's grammar has no place for it, where it stands" $
        let sources =
              [ ("or", (1, 1)),
                ("1 + or", (1, 5)),
                ("[ or ]", (1, 3)),
                ("(or)", (1, 2)),
                ("{ a = or; }", (1, 7)),
                ("f: f (or)", (1, 7)),
                ("or: 1", (1, 1)),
                ("or@{ }: 1", (1, 1)),
                ("{ a ? or }: 1", (1, 7)),
                ("or.x", (1, 1)),
                ("{ }.a or or", (1, 10)),
                ("f: f or or", (1, 9)),
                ("f: f or.x", (1, 8)),
                ("f: [ f or or ]", (1, 11)),
                ("s: s ? a or 1", (1, 10))
              ]
         in assertEqual "positions" [(source, Right at) | (source, at) <- sources] [(source, placeRefused source) | (source, _) <- sources],
      -- A formal is an identifier, so the set reading of the braces gets
      -- further: or is an attribute's name there, and the brace or the
      -- question mark after it is no equals sign.
      runTest "or is no formal" $
        assertEqual "alone" (Right (1, 6)) (placeRefused "{ or }: 1")
          `andThen` assertEqual "with a default" (Right (1, 6)) (placeRefused "{ or ? 1 }: 1"),
      -- Only a lambda's header has an @, so once it is read the header is
      -- committed to: what follows it is refused where it stands, not at
      -- the @ as a set or an identifier read on its own.  The name after a
      -- set pattern, and a formal of one after a name, are identifiers.
      runTest "what is no identifier beside an @ is refused where it stands" $
        let sources =
              [ ("{ }@or: 1", (1, 5)),
                ("x@{ or }: 1", (1, 5)),
                ("{ }@1: 1", (1, 5)),
                ("x@{ 1 }: 1", (1, 5))
              ]
         in assertEqual "positions" [(source, Right at) | (source, at) <- sources] [(source, placeRefused source) | (source, _) <- sources],
      -- Upstream's grammar reads a let ... in, an if, a with and an assert
      -- only as a whole expression (expr_function and expr_if in
      -- parser.y), above its operators, calls and lists, so each is
      -- refused as an operand, an argument, an element of a list and the
      -- default of a select: an if, a with and an assert where it stands,
      -- and a let at the token after it, where only the brace of a legacy
      -- let goes.  Each position is upstream's.
      runTest "let, if, with and assert are refused where a simple expression goes" $
        let sources =
              [ ("1 + if true then 1 else 2", (1, 5)),
                ("true -> with { }; true", (1, 9)),
                ("[ ] ++ assert true; [ ]", (1, 8)),
                ("2 * let x = 1; in x", (1, 9)),
                ("f if true then 1 else 2", (1, 3)),
                ("f with { }; 1", (1, 3)),
                ("f assert true; 1", (1, 3)),
                ("f let x = 1; in x", (1, 7)),
                ("[ if true then 1 else 2 ]", (1, 3)),
                ("[ with { }; 1 ]", (1, 3)),
                ("[ assert true; 1 ]", (1, 3)),
                ("[ let x = 1; in x ]", (1, 7)),
                ("!if true then true else false", (1, 2)),
                ("-let x = 1; in x", (1, 6)),
                ("{ }.a or with { }; 1", (1, 10)),
                ("{ }.a or let in 1", (1, 14)),
                ("[ let ]", (1, 7)),
                ("if true then 1 + if true then 1 else 2 else 3", (1, 18))
              ]
         in assertEqual "positions" [(source, Right at) | (source, at) <- sources] [(source, placeRefused source) | (source, _) <- sources],
      runTest "an if in an operand's place is unexpected, and a let there wants a brace" $
        assertEqual "if" (Right (1, 5, "unexpected 'if'")) (errorAt <$> syntaxErrorOf "1 + if true then 1 else 2")
          `andThen` assertEqual "let" (Right (1, 9, "expected '{' but got identifier 'x'")) (errorAt <$> syntaxErrorOf "1 + let x = 1; in x"),
      -- Each of the four runs to the end of the expression it is, so what
      -- follows its body is read by what encloses it: a second or after a
      -- call with or that ends the body, or a select from one, is refused
      -- there as it is anywhere.
      runTest "what follows the body of let, if, with and assert is read by what encloses it" $
        let sources =
              [ ("let f = x: x; or = 2; in f or.x", (1, 30)),
                ("let f = x: x; or = 1; in if true then f else f or or", (1, 51)),
                ("f: with { }; f or or", (1, 19)),
                ("f: assert true; f or.x", (1, 21))
              ]
         in assertEqual "positions" [(source, Right at) | (source, at) <- sources] [(source, placeRefused source) | (source, _) <- sources],
      runTest "a keyword written as a string is an attribute name" $
        assertEval "quoted" "let s = { \"if\" = 1; inherit ({ \"rec\" = 2; }) \"rec\"; }; in s.\"if\" + s.\"rec\"" (VInt 3),
      -- true, false and null are names upstream's base environment binds,
      -- so any binding shadows them, but a with does not, as it shadows no
      -- static binding.  Unshadowed, each is read as its literal.
      runTest "a let, a recursive set and a lambda shadow true, false and null" $
        assertEval "shadowed" "[ (let true = 1; in true) (let null = 2; in null) (rec { false = 3; x = false; }.x) ((true: true) 6) (({ null ? 7 }: null) { }) ] == [ 1 2 3 6 7 ]" (VBool True),
      runTest "a with does not shadow true" $
        assertEval "with" "with { true = 4; }; true" (VBool True)
    ]
  where
    errorAt err = (peLine err, peCol err, peMessage err)
    placeRefused source = (\err -> (peLine err, peCol err)) <$> syntaxErrorOf source
    definedAt lineColumn = "already defined at \x00ABstring\x00BB:" <> lineColumn
    duplicateFormal name = "duplicate formal function argument '" <> name <> "'"

-- | The keywords upstream's lexer makes tokens of their own (its rules
-- from @if@ to @inherit@ in lexer.l), none of which its grammar takes as
-- an attribute name.
refusedAttrKeywords :: [Text]
refusedAttrKeywords = ["if", "then", "else", "assert", "with", "let", "in", "rec", "inherit"]

-- ---------------------------------------------------------------------------
-- Tests: Parser warnings
-- ---------------------------------------------------------------------------

-- | What the parser warns of, where upstream's does: a simple expression
-- called with @or@ where a later release will read the @or@ another way
-- (@ExprCall::warnIfCursedOr@ in nixexpr.cc, which the @expr_app@,
-- @expr_select@ and @list@ rules of parser.y call).  Each expectation is
-- nix-instantiate 2.36.0's.
testParseWarnings :: IO [Bool]
testParseWarnings = do
  putStrLn "parser/warnings"
  sequence
    [ runTest "a call with or warns as an argument, an element of a list and the default of a select" $
        assertEqual "argument" [called 3 "a or"] (warningsOf "f a or")
          `andThen` assertEqual "argument before another" [called 3 "a or"] (warningsOf "f a or b")
          `andThen` assertEqual "element" [called 3 "f or"] (warningsOf "[ f or ]")
          `andThen` assertEqual "default" [called 8 "f or"] (warningsOf "s.a or f or"),
      -- There the call is the application either reading of or makes.
      runTest "a call with or that is the function of an application, or a whole expression, warns of nothing" $
        assertEqual "alone" [] (warningsOf "f or")
          `andThen` assertEqual "applied" [] (warningsOf "f or a b")
          `andThen` assertEqual "operands" [] (warningsOf "f or + g or")
          `andThen` assertEqual "in parentheses" [] (warningsOf "[ (f or) ] ++ g (f or)"),
      runTest "or as an attribute's name and before a default warns of nothing" $
        assertEqual "names" [] (warningsOf "{ or = s.or or 1; inherit (s) or; } ? or"),
      runTest "the warning quotes the source from the simple expression to the end of its or" $
        assertEqual "parenthesis" [called 3 "(g a) or"] (warningsOf "f (g a) or")
          `andThen` assertEqual "set" [called 3 "{ a = 1; }  or"] (warningsOf "[ { a = 1; }  or ]")
          -- A column counts bytes, as upstream's does.
          `andThen` assertEqual "after a two-byte character" [called 8 "g or"] (warningsOf "[ \"\233\" g or ]"),
      -- A line of the source ends at a line feed, a carriage return and
      -- line feed or a carriage return alone, and the quotation has a line
      -- feed for each (Pos::getSnippetUpTo in position.cc).
      runTest "the lines of a quoted expression are joined by line feeds" $
        assertEqual
          "lines"
          [OrAsIdentifier (testPos 1 3) "(x:\n\tx) or", OrAsIdentifier (testPos 2 8) "(y:\ny) or"]
          (warningsOf "[ (x:\r\n\tx) or (y:\ry) or ]"),
      -- A rule's action warns once the rule is read, so a call inside
      -- another warns first.
      runTest "warnings come in the order upstream's rules are read" $
        assertEqual "nested" [called 5 "1 or", called 3 "[ 1 or ] or"] (warningsOf "[ [ 1 or ] or ]")
          `andThen` assertEqual "in turn" [called 3 "1 or", called 8 "2 or"] (warningsOf "[ 1 or 2 or ]"),
      -- Upstream has printed a warning by the time a later token fails the
      -- parse or a variable fails to bind.
      runTest "a source that fails after a warning has warned" $
        assertEqual "syntax error" ([called 3 "1 or"], Right (1, 10)) (warnedThenRefusedAt "[ 1 or ] )")
          `andThen` assertEqual "in the list" ([called 3 "1 or"], Right (1, 8)) (warnedThenRefusedAt "[ 1 or )")
          `andThen` assertEqual "undefined variable" [called 3 "g or"] (warningsOf "[ g or ]")
          `andThen` assertUnbound "undefined variable" "[ g or ]" "g",
      -- The formals reading fails at the plus, past where the set reading
      -- fails, so its failure is the one reported, with what it warned of.
      runTest "the reading whose failure is reported is the one whose warnings are" $
        assertEqual "formals" ([called 9 "1 or"], Right (1, 18)) (warnedThenRefusedAt "{ a ? [ 1 or ] } + 1"),
      runTest "a warning is worded as upstream's" $
        assertEqual
          "rendered"
          (TE.encodeUtf8 "at \x00ABstring\x00BB:1:3: This expression uses `or` as an identifier in a way that will change in a future Nix release.\nWrap this entire expression in parentheses to preserve its current meaning:\n    (a or)\nGive feedback at https://github.com/NixOS/nix/pull/11121")
          (renderParseWarning (called 3 "a or")),
      -- Upstream writes the source's bytes into the warning as they are
      -- (ExprCall::warnIfCursedOr in nixexpr.cc).
      runTest "a warning quotes a byte that is not UTF-8 as it is" $
        let warnings = parseWarnings (parseNix PosixHost testBaseDir testOrigin "f \"\xFF\" or")
         in assertEqual "warned" [called 3 "\"\xFF\" or"] warnings
              `andThen` assertEqual "rendered" [True] (map (("\n    (\"\xFF\" or)\n" `BS.isInfixOf`) . renderParseWarning) warnings)
    ]
  where
    called column = OrAsIdentifier (testPos 1 column)
    warningsOf = parseWarnings . parseNix PosixHost testBaseDir testOrigin . TE.encodeUtf8
    warnedThenRefusedAt source = case parseNix PosixHost testBaseDir testOrigin (TE.encodeUtf8 source) of
      Parse warnings (Left (SyntaxError _ err _)) -> (warnings, Right (peLine err, peCol err))
      Parse warnings other -> (warnings, Left (T.pack (show other)))

-- | What an import reports of its file's warnings.  Upstream's parser
-- prints them as it reads a file, so @import@, which keeps a file's
-- parse, warns of a file once however often it is imported, whether the
-- evaluation of the file fails or not, and @scopedImport@, which keeps
-- none, each time; and a file that fails to bind has warned first, and
-- does not warn again when it is imported again.  Each is a warning at
-- upstream's warning level, quoting the file's bytes as they are.
testParseWarningsIO :: IO [Bool]
testParseWarningsIO = do
  putStrLn "parser/warnings-io"
  tmpBase <- getTemporaryDirectory
  let testDir = tmpBase </> "nova-nix-test-parse-warnings"
      calledFile = nixQuotedPath (testDir </> "called.nix")
      unboundFile = nixQuotedPath (testDir </> "unbound.nix")
      failingFile = nixQuotedPath (testDir </> "failing.nix")
      byteFile = nixQuotedPath (testDir </> "byte.nix")
      -- What an action over a session returns and the messages the
      -- session's logger was given, in order.
      logged action = do
        messages <- newIORef []
        storeDir <- evalNixIOStoreDir
        st <- newEvalStateWith (textLogger (\_ message -> modifyIORef' messages (message :)) (const (pure ()))) unrestrictedPolicy [] (testSessionStore storeDir) storeDir testDir
        result <- action st
        said <- readIORef messages
        pure (result, reverse said)
      -- An evaluation's result and each message its session's logger was
      -- given, with its level, as the bytes it is, in order.
      leveled source = do
        messages <- newIORef []
        storeDir <- evalNixIOStoreDir
        st <- newEvalStateWith (plainLogger (\level message -> modifyIORef' messages ((level, message) :)) (const (pure ()))) unrestrictedPolicy [] (testSessionStore storeDir) storeDir testDir
        result <- evalNixIOIn st testDir source
        said <- readIORef messages
        pure (result, reverse said)
      -- An evaluation's result and the messages its session's logger was
      -- given, in order.
      logging source = logged (\st -> evalNixIOIn st testDir source)
      -- The results of the same evaluation run twice in one session, and
      -- the messages its logger was given.
      loggingTwice source = logged (\st -> (,) <$> evalNixIOIn st testDir source <*> evalNixIOIn st testDir source)
      -- Whether a message is the warning of a call with or in a file.  Its
      -- position names the file by the path the import read, so it is
      -- checked by the file's name.
      warnsOf file column expression message =
        "warning: at " `T.isPrefixOf` message
          && T.drop (T.length "at ") (TE.decodeUtf8Lenient (renderParseWarning (OrAsIdentifier (SrcPos (SourceFile file) 1 column) expression))) `T.isSuffixOf` message
      expectLogged label source checkResult expected = do
        (result, said) <- logging source
        runTest label $
          checkResult result
            `andThen` if length said == length expected && and (zipWith ($) expected said)
              then Pass
              else Fail (label <> ": logged " <> T.pack (show said))
      expectLoggedTwice label source checkResult expected = do
        ((once, again), said) <- loggingTwice source
        runTest label $
          checkResult once
            `andThen` checkResult again
            `andThen` if length said == length expected && and (zipWith ($) expected said)
              then Pass
              else Fail (label <> ": logged " <> T.pack (show said))
      twice call = "builtins.length (" <> call <> ") + builtins.length (" <> call <> ")"
      -- Whether an import of the file fails where a tryEval catches it.
      caughtTwice call = "(builtins.tryEval (" <> call <> ")).success || (builtins.tryEval (" <> call <> ")).success"
      refusedAsUnbound = \case
        Left err | "undefined variable 'g'" `T.isPrefixOf` err -> Pass
        other -> Fail ("expected an undefined variable, got " <> T.pack (show other))
  bracket_
    ( do
        createDirectoryIfMissing True testDir
        TIO.writeFile (testDir </> "called.nix") "let or = 1; in [ 1 or ]\n"
        TIO.writeFile (testDir </> "unbound.nix") "[ g or ]\n"
        TIO.writeFile (testDir </> "failing.nix") "let or = 1; in builtins.seq [ 1 or ] (throw \"x\")\n"
        BS.writeFile (testDir </> "byte.nix") "let or = 1; in [ \"\xFF\" or ]\n"
    )
    ( do
        exists <- doesDirectoryExist testDir
        when exists (removeDirectoryRecursive testDir)
    )
    $ sequence
      [ expectLogged
          "an import warns of its file once, however often the file is imported"
          (twice ("import " <> calledFile))
          (assertEqual "value" (Right (VInt 2)))
          [warnsOf "called.nix" 18 "1 or"],
        expectLogged
          "a scopedImport warns of its file each time it reads it"
          (twice ("builtins.scopedImport { } " <> calledFile))
          (assertEqual "value" (Right (VInt 2)))
          [warnsOf "called.nix" 18 "1 or", warnsOf "called.nix" 18 "1 or"],
        expectLogged
          "an import whose file fails to bind has warned of the file first"
          ("import " <> unboundFile)
          refusedAsUnbound
          [warnsOf "unbound.nix" 3 "g or"],
        expectLogged
          "an import warns of its file once when the evaluation of the file fails and is caught"
          (caughtTwice ("import " <> failingFile))
          (assertEqual "value" (Right (VBool False)))
          [warnsOf "failing.nix" 31 "1 or"],
        expectLoggedTwice
          "an import whose file failed to bind fails again without warning again"
          ("import " <> unboundFile)
          refusedAsUnbound
          [warnsOf "unbound.nix" 3 "g or"],
        -- Upstream's evaluator warns of its own at its warning level
        -- (Logger::warn in logging.cc), builtins.warn too (prim_warn), and
        -- traces at its error level (prim_trace).
        do
          (result, said) <- leveled ("let h = builtins.convertHash { hash = \"sha256-47DEQpj8HBSa+/TImW+5JCeuQeRkm5NMpJWZG3hSuFU=\"; toHashFormat = \"base32\"; }; in builtins.seq h (builtins.trace \"t\" (builtins.warn \"w\" (builtins.length (import " <> byteFile <> "))))")
          runTest "an evaluation warns at upstream's warning level, whatever warns, and traces at its error level" $
            assertEqual "value" (Right (VInt 1)) result
              `andThen` assertEqual
                "the messages before the import's"
                [(LevelWarn, "warning: \"base32\" is a deprecated alias for hash format \"nix32\"."), (LevelError, "trace: t"), (LevelWarn, "evaluation warning: w")]
                (take 3 said)
              `andThen` case drop 3 said of
                [(LevelWarn, message)] | "\n    (\"\xFF\" or)\n" `BS.isInfixOf` message -> Pass
                other -> Fail ("the import's warning, quoting the byte as it is: " <> T.pack (show other))
      ]

-- ---------------------------------------------------------------------------
-- Tests: Source bytes
-- ---------------------------------------------------------------------------

-- | A source is bytes, as upstream's lexer reads it (lexer.l at 2.24.9): a
-- string literal's bytes are its value's whether or not they are UTF-8,
-- every other token is ASCII, and a byte order mark selects UTF-16, read
-- as its UTF-8.
testSourceBytes :: IO [Bool]
testSourceBytes = do
  putStrLn "parser/source-bytes"
  let quickCheckPasses property = do
        result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} property
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))
      -- NUL is left out: upstream refuses a literal that holds one
      -- (unescapeStr, lexer.l at 2.36.0).
      literalBytes = BS.pack <$> QC.listOf (QC.choose (1, maxBound :: Word8))
      literalText = T.pack <$> QC.listOf (QC.arbitrary `QC.suchThat` (/= '\NUL'))
      -- An LF would end the line, and a NUL is refused as literalText's
      -- is; 'stringLiteralText' escapes a CR.
      lineText = T.pack <$> QC.listOf (QC.arbitrary `QC.suchThat` (`notElem` ['\n', '\NUL']))
      utf16Le = (BS.pack [0xFF, 0xFE] <>) . TE.encodeUtf16LE
      utf16Be = (BS.pack [0xFE, 0xFF] <>) . TE.encodeUtf16BE
      errorAt err = (peLine err, peCol err, peMessage err)
      placeOf err = (peLine err, peCol err)
      refusedNul text = "input string '" <> text <> "' cannot be represented as Nix string because it contains null bytes"
  sequence
    [ runTestM "a string literal's bytes are its value's" $
        quickCheckPasses $
          QC.forAll literalBytes $ \bytes ->
            evalNixBytes (stringLiteralBytes bytes) QC.=== Right (VStr bytes emptyContext),
      runTestM "a UTF-16 source is read as its UTF-8, in either byte order" $
        quickCheckPasses $
          QC.forAll literalText $ \text ->
            let expected = Right (VStr (TE.encodeUtf8 text) emptyContext)
             in evalNixBytes (utf16Le (stringLiteralText text)) QC.=== expected
                  QC..&&. evalNixBytes (utf16Be (stringLiteralText text)) QC.=== expected,
      runTest "an indented string keeps bytes that are not UTF-8" $
        assertEqual "value" (Right (VStr (BS.pack [0x61, 0xFF, 0x62]) emptyContext)) (evalNixBytes ("''" <> BS.pack [0x61, 0xFF, 0x62] <> "''")),
      runTest "a comment may hold bytes that are not UTF-8" $
        assertEqual "value" (Right (VInt 1)) (evalNixBytes ("# " <> BS.pack [0xFF] <> "\n/* " <> BS.pack [0xC3, 0x28] <> " */ 1")),
      -- From 2.26.0 upstream refuses a string token that holds a NUL
      -- (unescapeStr and the IND_STR rule, lexer.l at 2.36.0), once it has
      -- read the token, whatever follows: at the token's start, quoting
      -- its text, escapes resolved, with each NUL as U+2400.
      runTest "a string that holds a NUL is refused at the token that holds it" $
        assertEqual "after an interpolation" (Right (1, 9, refusedNul "b\x2400\nd")) (errorAt <$> syntaxErrorOfBytes "\"a${\"c\"}b\0\r\nd\"")
          `andThen` assertEqual "indented" (Right (2, 1, refusedNul "  a\x2400\&b")) (errorAt <$> syntaxErrorOfBytes "''\n  a\0b''")
          `andThen` assertEqual "indented, a dollar before it" (Right (1, 3, refusedNul "$\x2400")) (errorAt <$> syntaxErrorOfBytes "''$\0''")
          `andThen` assertEqual "where the input ends" (Right (1, 2, refusedNul "a\x2400\&b")) (errorAt <$> syntaxErrorOfBytes "\"a\0b")
          `andThen` assertEqual "where the input ends in an escape" (Right (1, 2, refusedNul "x\x2400")) (errorAt <$> syntaxErrorOfBytes "\"x\0\\")
          `andThen` assertEqual "indented, where the input ends" (Right (1, 3, refusedNul "a\x2400")) (errorAt <$> syntaxErrorOfBytes "''a\0")
          `andThen` assertEqual "beside an escaped NUL" (Right (1, 2, refusedNul "\x2400\x2400")) (errorAt <$> syntaxErrorOfBytes "\"\\\0\0\""),
      -- unescapeStr looks for a NUL only among the bytes no backslash
      -- escapes.
      runTest "a NUL a backslash escapes is kept" $
        assertEqual "double-quoted" (Right (VStr "a\0b" emptyContext)) (evalNixBytes "\"a\\\0b\"")
          `andThen` assertEqual "indented" (Right (VStr "a\0b" emptyContext)) (evalNixBytes "''a''\\\0b''"),
      -- Elsewhere upstream's scanner returns a NUL as the token it is,
      -- zero, which bison reads as end of file (lexer.l), and places an
      -- unexpected end of file past it (error in parser.cc at 2.36.0).
      runTest "a NUL outside a string or a comment ends the input" $
        assertEqual "after an expression" (Right (VInt 1)) (evalNixBytes "1\0garbage \"")
          `andThen` assertEqual "in comments" (Right (VInt 2)) (evalNixBytes "# \0\n/* \0 */ 2")
          `andThen` assertEqual "after a path's interpolation" (Right (VPath "/a/b")) (evalNixBytes "/a/${\"b\"}\0")
          `andThen` assertEqual "where more is needed" (Right (2, 8)) (placeOf <$> syntaxErrorOfBytes "let\n  a = \0 1;\nin a")
          `andThen` assertEqual "alone" (Right (1, 2)) (placeOf <$> syntaxErrorOfBytes "\0"),
      -- Upstream's PATH_CHAR is ASCII (lexer.l): the byte ends the path
      -- and starts no token of its own.
      runTest "a byte outside ASCII ends a path" $
        assertEqual "error" (Right (1, 4, "unexpected byte 0xff")) (errorAt <$> syntaxErrorOfBytes ("./a" <> BS.pack [0xFF] <> "b")),
      runTest "a string attribute name must be UTF-8" $
        assertEqual "error" (Right (1, 3, "attribute name is not valid UTF-8")) (errorAt <$> syntaxErrorOfBytes ("{ \"" <> BS.pack [0xFF] <> "\" = 1; }")),
      -- A dot commits to the key after it, so the key's error is the one
      -- reported, not a complaint about the dot.
      runTest "a string attribute name after a dot must be UTF-8" $
        assertEqual "error" (Right (1, 5, "attribute name is not valid UTF-8")) (errorAt <$> syntaxErrorOfBytes ("{ a.\"" <> BS.pack [0xFF] <> "\" = 1; }")),
      runTest "a string name after a dot in a has-attribute path must be UTF-8" $
        assertEqual "error" (Right (1, 9, "attribute name is not valid UTF-8")) (errorAt <$> syntaxErrorOfBytes ("{ } ? a.\"" <> BS.pack [0xFF] <> "\"")),
      runTest "a quoted inherit name must be UTF-8" $
        assertEqual "error" (Right (1, 17, "attribute name is not valid UTF-8")) (errorAt <$> syntaxErrorOfBytes ("{ inherit ({ }) \"" <> BS.pack [0xFF] <> "\"; }")),
      runTest "a UTF-8 byte order mark is dropped" $
        assertEqual "value" (Right (VInt 1)) (evalNixBytes (BS.pack [0xEF, 0xBB, 0xBF] <> "1")),
      runTest "an unpaired UTF-16 surrogate is a syntax error where it stands" $
        assertEqual "error" (Right (2, 3, "unpaired UTF-16 surrogate")) (errorAt <$> syntaxErrorOfBytes (utf16Le "1\n +" <> BS.pack [0x00, 0xD8])),
      runTest "a bare CR ends a line for a UTF-16 source's error" $
        assertEqual "error" (Right (2, 3, "unpaired UTF-16 surrogate")) (errorAt <$> syntaxErrorOfBytes (utf16Le "1\r +" <> BS.pack [0x00, 0xD8])),
      runTest "a UTF-16 source with an odd byte at its end is a syntax error" $
        assertEqual "error" (Right (1, 2, "UTF-16 source with an odd number of bytes")) (errorAt <$> syntaxErrorOfBytes (utf16Be "1" <> BS.pack [0x41])),
      runTest "a UTF-16 source's error column counts the UTF-8 bytes before it" $
        assertEqual "error" (Right (1, 7, "unpaired UTF-16 surrogate")) (errorAt <$> syntaxErrorOfBytes (utf16Le "\"\233\" +" <> BS.pack [0x00, 0xD8])),
      -- A position is in the source as the lexer read it: without a byte
      -- order mark, and for UTF-16 that cannot be read, the UTF-8 of what
      -- stands before the code unit refused.
      runTest "a syntax error after a UTF-8 byte order mark is reported in the source without the mark" $
        assertEqual "report" (Left "unexpected ';'\nat <test>:1:7:\n     1| { a = ; }\n      |       ^") (reported (BS.pack [0xEF, 0xBB, 0xBF] <> "{ a = ; }")),
      runTest "a UTF-16 source that cannot be read is reported with the lines read before the code unit refused" $
        assertEqual "report" (Left "unpaired UTF-16 surrogate\nat <test>:2:3:\n     1| 1\n     2|  +\n      |   ^") (reported (utf16Le "1\n +" <> BS.pack [0x00, 0xD8])),
      -- Upstream's column is one past a position's byte offset from the
      -- start of its line (PosTable::operator[], nixexpr.cc at 2.24.9).
      runTestM "a token's column is one past the bytes before it on its line" $
        quickCheckPasses $
          QC.forAll lineText $ \text ->
            let literal = TE.encodeUtf8 (stringLiteralText text)
                columnsOfX = map (\tok -> (locLine tok, locCol tok)) . filter ((== TokIdent "x") . locToken)
             in (columnsOfX <$> tokenize "<test>" (literal <> " x")) QC.=== Right [(1, BS.length literal + 2)]
    ]

-- | Bytes as a double-quoted literal of them: each byte with a meaning
-- there escaped ('literalEscape'), every other kept as it is.
stringLiteralBytes :: BS.ByteString -> BS.ByteString
stringLiteralBytes bytes = "\"" <> BS8.concatMap escaped bytes <> "\""
  where
    escaped c = maybe (BS8.singleton c) TE.encodeUtf8 (literalEscape c)

-- | Text as a double-quoted literal of it, escaped as 'stringLiteralBytes'.
stringLiteralText :: Text -> Text
stringLiteralText text = "\"" <> T.concatMap escaped text <> "\""
  where
    escaped c = fromMaybe (T.singleton c) (literalEscape c)

-- | The escape a character needs in a double-quoted literal: the quote,
-- the backslash, the dollar, and the carriage return, which a raw literal
-- reads as a newline (unescapeStr, lexer.l at 2.24.9).
literalEscape :: Char -> Maybe Text
literalEscape '"' = Just "\\\""
literalEscape '\\' = Just "\\\\"
literalEscape '$' = Just "\\$"
literalEscape '\r' = Just "\\r"
literalEscape _ = Nothing

-- ---------------------------------------------------------------------------
-- Tests: String attribute keys
-- ---------------------------------------------------------------------------

-- | A key written as a string or as @${ expr }@ is a name when upstream's
-- parser builds its expression as a plain string, and dynamic otherwise
-- (the @attrpath@ and @attrs@ rules of parser.y).
testStringAttrKeys :: IO [Bool]
testStringAttrKeys = do
  putStrLn "parser/string-attr-keys"
  let quickCheckPasses property = do
        result <- QC.quickCheckWithResult QC.stdArgs {QC.chatty = False} property
        pure (if QC.isSuccess result then Pass else Fail (T.pack (QC.output result)))
      parsedAs source = (\parsed -> (parsedNames parsed, parsedExpr parsed)) <$> parseResult (parseNix PosixHost testBaseDir testOrigin (TE.encodeUtf8 source))
      keyText = T.pack <$> QC.listOf (QC.arbitrary `QC.suchThat` (/= '\NUL'))
      errorAt err = (peLine err, peCol err, peMessage err)
      boundAt name = EAttrs False [NamedBinding (testPos 1 3) (StaticKey name) (ELit (NixInt 1))] NoCaptureInfo
  sequence
    [ runTest "a key of an interpolated plain string is a name" $
        assertParse "plain string" "{ ${\"a\"} = 1; }" (boundAt "a"),
      runTest "a key of a parenthesized plain string is a name" $
        assertParse "parenthesized" "{ ${(\"a\")} = 1; }" (boundAt "a"),
      runTest "a key of an interpolated URI is a name" $
        assertParse "uri" "{ ${a:b} = 1; }" (boundAt "a:b"),
      runTestM "a key interpolating a string literal is the key the literal is" $
        quickCheckPasses $
          QC.forAll keyText $ \text ->
            let literal = stringLiteralText text
             in parsedAs ("{ ${" <> literal <> "} = 1; }") QC.=== parsedAs ("{ " <> literal <> " = 1; }"),
      runTest "an interpolated name must be UTF-8" $
        assertEqual "error" (Right (1, 3, "attribute name is not valid UTF-8")) (errorAt <$> syntaxErrorOfBytes ("{ ${\"" <> BS.pack [0xFF] <> "\"} = 1; }")),
      -- An indented string is a plain string to upstream's parser when
      -- stripIndentation (parser-state.hh at 2.36.0) leaves no more than
      -- one piece of it: its text, or an interpolation of a plain string.
      runTest "a key of an indented string is a name" $
        assertParse "indented" "{ ${''a''} = 1; }" (boundAt "a"),
      runTest "a key of a parenthesized indented string is a name" $
        assertParse "indented parenthesized" "{ ${(''a'')} = 1; }" (boundAt "a"),
      runTest "a key of an indented string is named by what stripping its indentation leaves" $
        assertParse "indented stripped" "{ ${''\n    a\n   b\n  ''} = 1; }" (boundAt " a\nb\n"),
      runTest "a key of an indented string of spaces is the empty name" $
        assertParse "indented spaces" "{ ${''  ''} = 1; }" (boundAt ""),
      runTest "a key of an indented string of nothing is the empty name" $
        assertParse "indented empty" "{ ${''''} = 1; }" (boundAt ""),
      runTest "a key of an indented string of one escape is a name" $
        assertParse "indented escape" "{ ${''''$''} = 1; }" (boundAt "$"),
      runTest "a key of an indented string interpolating a plain string alone is a name" $
        assertParse "indented interpolating" "{ ${''  ${\"a\"}''} = 1; }" (boundAt "a"),
      runTest "a key of an indented string interpolating an indented string alone is a name" $
        assertParse "indented nested" "{ ${''${''a''}''} = 1; }" (boundAt "a"),
      runTest "a key of an indented string binds in a let" $
        assertEval "indented let" "let ${''  a''} = 1; in a" (VInt 1),
      runTest "a key of an indented string is inherited" $
        assertEval "indented inherit" "let a = 1; in { inherit ${''a''}; }.a" (VInt 1),
      runTest "a path through an indented string merges with the name written bare" $
        assertEval "indented merge" "{ ${''a''}.b = 1; a.c = 2; }.a.c" (VInt 2),
      runTest "an indented string naming an attribute twice is a parse error at the second" $
        assertEqual "error" (Right (1, 17, "attribute 'a' already defined at \x00ABstring\x00BB:1:3")) (errorAt <$> syntaxErrorOf "{ ${''a''} = 1; a = 2; }"),
      -- Two pieces or more are a concatenation, text alone too: each
      -- token the lexer makes of the string is a piece.
      runTest "a key of an indented string with an escape in its text stays dynamic" $
        assertEqual "error" (Right (1, 1, "dynamic attributes not allowed in let")) (errorAt <$> syntaxErrorOf "let ${''a''$b''} = 1; in 1"),
      runTest "a key of an indented string with a dollar before a quote stays dynamic" $
        assertEqual "error" (Right (1, 1, "dynamic attributes not allowed in let")) (errorAt <$> syntaxErrorOf "let ${''a$'b''} = 1; in 1"),
      runTest "a key of an indented string with a quote before a dollar stays dynamic" $
        assertEqual "error" (Right (1, 1, "dynamic attributes not allowed in let")) (errorAt <$> syntaxErrorOf "let ${''a'$b''} = 1; in 1"),
      runTest "a key of an indented string with a dollar and a quote that pair with other bytes is a name" $
        assertParse "indented paired" "{ ${''a$$'b''} = 1; }" (boundAt "a$$'b"),
      runTest "a key of an indented string with text beside an interpolation stays dynamic" $
        assertEqual "error" (Right (1, 1, "dynamic attributes not allowed in let")) (errorAt <$> syntaxErrorOf "let ${''${\"a\"}  ''} = 1; in 1"),
      runTest "a key of an indented string interpolating what is no plain string stays dynamic" $
        assertEqual "error" (Right (1, 1, "dynamic attributes not allowed in let")) (errorAt <$> syntaxErrorOf "let ${''${\"a\" + \"\"}''} = 1; in 1"),
      runTest "an inherited indented string that is dynamic is refused at its start" $
        assertEqual "error" (Right (1, 25, "dynamic attributes not allowed in inherit")) (errorAt <$> syntaxErrorOf "let a = 1; in { inherit ${''a${\"\"}b''}; }"),
      runTest "a key of an interpolated plain string binds in a let" $
        assertEval "let" "let ${\"a\"} = 1; in a" (VInt 1),
      runTest "a key of a URI binds in a let" $
        assertEval "let uri" "let ${a:b} = 1; in 2" (VInt 2),
      runTest "a key of an interpolated plain string is inherited" $
        assertEval "inherit" "let a = 1; in { inherit ${\"a\"}; }.a" (VInt 1),
      runTest "a key of an interpolated plain string is inherited from a set" $
        assertEval "inherit from" "{ inherit ({ a = 1; }) ${\"a\"}; }.a" (VInt 1),
      runTest "a key of an interpolated plain string is in a rec set's scope" $
        assertEval "rec" "(rec { ${\"a\"} = 1; b = a; }).b" (VInt 1),
      runTest "a path through an interpolated plain string merges with the name written bare" $
        assertEval "merge" "{ ${\"a\"}.b = 1; a.c = 2; }.a.b" (VInt 1),
      runTest "an interpolated plain string naming an attribute twice is a parse error" $
        assertParseFail "duplicate" "{ b = 1; ${\"b\"} = 2; }",
      runTest "a key of an interpolated string with interpolation stays dynamic" $
        assertParseFail "interpolated" "let ${\"${\"a\"}\"} = 1; in a",
      runTest "an inherited key that is dynamic is refused at its start" $
        assertEqual "error" (Right (1, 25, "dynamic attributes not allowed in inherit")) (errorAt <$> syntaxErrorOf "let a = 1; in { inherit ${\"a\" + \"\"}; }"),
      runTest "an inherited string with interpolation is refused at its quote" $
        assertEqual "error" (Right (1, 11, "dynamic attributes not allowed in inherit")) (errorAt <$> syntaxErrorOf "{ inherit \"${\"a\"}\"; }"),
      -- A dynamic key at the top of a let is refused at the let, once the
      -- body has parsed, as upstream's rule refuses it (parser.y).
      runTest "a dynamic key in a let is refused at the let" $
        assertEqual "error" (Right (1, 1, "dynamic attributes not allowed in let")) (errorAt <$> syntaxErrorOf "let ${\"a\" + \"\"} = 1; in a"),
      runTest "a string key with interpolation in a let is refused at the let" $
        assertEqual "error" (Right (1, 1, "dynamic attributes not allowed in let")) (errorAt <$> syntaxErrorOf "let \"${\"a\"}\" = 1; in 1"),
      runTest "a syntax error in a let's body is reported before its dynamic key" $
        assertEqual "error" (Right (1, 26, "unexpected end of input")) (errorAt <$> syntaxErrorOf "let ${\"a\" + \"\"} = 1; in (")
    ]

-- ---------------------------------------------------------------------------
-- Tests: Parser integration
-- ---------------------------------------------------------------------------

testParserIntegration :: IO [Bool]
testParserIntegration = do
  putStrLn "parser/integration"
  sequence
    [ runTest "shell.nix pattern" $
        assertRight "shell.nix" (parsedExpr <$> parseResult (parseNix PosixHost testBaseDir testOrigin "{ pkgs ? import <nixpkgs> {} }: pkgs.mkShell { buildInputs = [ pkgs.ghc ]; }")) $ \case
          ELambda {} -> Pass
          other -> Fail ("expected ELambda, got: " <> T.pack (show other)),
      runTest "let with multiple bindings" $
        assertParse
          "multi-let"
          "let x = 1; y = 2; in x + y"
          ( ELet
              [ NamedBinding (testPos 1 5) (StaticKey "x") (ELit (NixInt 1)),
                NamedBinding (testPos 1 12) (StaticKey "y") (ELit (NixInt 2))
              ]
              (EBinary OpAdd (EResolvedVar 0 0) (EResolvedVar 0 1))
              NoCaptureInfo
          ),
      runTest "nested attr set" $
        -- Normalization hoists a nested attrpath into nested literal sets
        -- (upstream parser.y addAttr), so a.b.c = 1 parses like
        -- a = { b = { c = 1; }; }, every level at the path's position.
        assertParse
          "nested attrs"
          "{ a.b.c = 1; d = { e = 2; }; }"
          ( EAttrs
              False
              [ NamedBinding
                  (testPos 1 3)
                  (StaticKey "a")
                  ( EAttrs
                      False
                      [ NamedBinding
                          (testPos 1 3)
                          (StaticKey "b")
                          (EAttrs False [NamedBinding (testPos 1 3) (StaticKey "c") (ELit (NixInt 1))] NoCaptureInfo)
                      ]
                      NoCaptureInfo
                  ),
                NamedBinding (testPos 1 14) (StaticKey "d") (EAttrs False [NamedBinding (testPos 1 20) (StaticKey "e") (ELit (NixInt 2))] NoCaptureInfo)
              ]
              NoCaptureInfo
          ),
      runTest "indented string" $
        assertRight "ind string" (parsedExpr <$> parseResult (parseNix PosixHost testBaseDir testOrigin "''hello''")) $ \case
          EIndStr _ -> Pass
          other -> Fail ("expected EIndStr, got: " <> T.pack (show other)),
      runTest "indented string escape is its own part" $
        assertRight "ind string esc" (parsedExpr <$> parseResult (parseNix PosixHost testBaseDir testOrigin "''a'''b''")) $ \case
          EIndStr [StrLit "a", StrEsc "''", StrLit "b"] -> Pass
          other -> Fail ("expected literal, escape, literal, got: " <> T.pack (show other)),
      -- Positional let/rec resolution tests
      runTest "let inherit from outer lambda" $
        assertRight "let-inherit-lambda" (parsedExpr <$> parseResult (parseNix PosixHost testBaseDir testOrigin "x: let inherit x; in x")) $ \case
          -- x: let inherit x; in x
          -- The lambda formal x is at level 0, index 0.
          -- The let scope is level 0 (for the let body).
          -- The inherited variable resolves against the outer (lambda)
          -- scope, one level up from the let it is evaluated in.
          -- The body x resolves to level 0, index 0 (the let scope).
          ELambda _ _ (ELet [Inherit _ "x" _rhsExpr] (EResolvedVar 0 0) _) _ -> Pass
          other -> Fail ("expected ELambda with let-inherit, got: " <> T.pack (show other)),
      runTest "nested lambda in let" $
        assertEval
          "let-nested-lambda"
          "let f = x: x + 1; g = y: f y; in g 5"
          (VInt 6),
      runTest "rec attrs positional resolution" $
        assertEval
          "rec-positional"
          "let s = rec { a = 1; b = a + 1; }; in s.b"
          (VInt 2)
    ]

-- ---------------------------------------------------------------------------
-- Tests: __curPos
-- ---------------------------------------------------------------------------

-- | Each expected value is derived from upstream's source at 2.24.9: the
-- parser reads every @__curPos@ its @expr_simple@ rule reaches as an
-- @ExprPos@ at the identifier, whatever binds the name, while the
-- variable an @inherit@ copies is an @ExprVar@ built without that check
-- (parser.y); and @ExprPos::eval@ answers @EvalState::mkPos@ of that
-- position (eval.cc), the position set in a file and null in text with
-- no file behind it (@parseExprFromString@'s @Pos::String@).  The
-- expressions put every @__curPos@ under test past line 1, so the
-- @builtins.toJSON (@ 'jsonInFile' prefixes moves no column.
testCurPos :: IO [Bool]
testCurPos = do
  putStrLn "parse/curPos"
  sequence
    [ runTest "the parser reads __curPos as a position" $
        assertParse "position node" "__curPos" (EPos (SrcPos testOrigin 1 1)),
      inFile "a file gives the position it is written at" "\n  __curPos" (2, 3),
      inFile "a position in a set is at the identifier" "{\n  a = __curPos;\n}.a" (2, 7),
      inFile "a position in a function body is at the identifier" "(x:\n  __curPos) 1" (2, 3),
      inFile "a let binding the name does not shadow it" "let __curPos = 1; in\n  __curPos" (2, 3),
      inFile "a formal of the name does not shadow it" "(__curPos:\n  __curPos) 1" (2, 3),
      inFile "a with supplying the name does not shadow it" "with { __curPos = 1; };\n  __curPos" (2, 3),
      -- A column counts bytes (PosTable::operator[], nixexpr.cc), so the
      -- e-acute takes two.
      inFile "a column counts the bytes before it" "{\n  a = \"\233\"; b = __curPos;\n}.b" (2, 17),
      -- mkPos fills the set with buildBindings' alloc, whose attributes
      -- are at noPos, which mkPos answers null for.
      jsonInFile "a position's attributes have no position" "builtins.unsafeGetAttrPos \"line\" (\n  __curPos)" "null",
      runTest "text with no file gives null" $
        assertEval "text" "__curPos" VNull,
      runTest "a let binding the name in text gives null, not the binding" $
        assertEval "text let" "let __curPos = 1; in __curPos" VNull,
      runTest "an inherited __curPos is a variable" $
        assertEval "inherit" "let __curPos = 1; in { inherit __curPos; }.__curPos" (VInt 1),
      runTest "an inherited __curPos nothing binds is undefined" $
        assertUnbound "inherit unbound" "{ inherit __curPos; }" "__curPos",
      runTest "an attribute may be named __curPos" $
        assertEval "attribute" "{ __curPos = 1; }.__curPos" (VInt 1)
    ]
  where
    inFile label source (line, column) = jsonInFile label source (positionJson positionsFile line column)

-- ---------------------------------------------------------------------------
-- Tests: resolver static globals stay in sync with the root env
-- ---------------------------------------------------------------------------

-- | The two @addConstant@ calls marked @impureOnly@, which upstream skips
-- under @pure-eval@.
upstreamImpureOnlyNames :: Set.Set Text
upstreamImpureOnlyNames = Set.fromList ["__currentSystem", "__currentTime"]

-- | Binding accepts exactly the names upstream's base environment holds,
-- and the root environment binds exactly the names binding accepts, under
-- each policy, every one of them to a value that forces.
testStaticGlobalsSync :: IO [Bool]
testStaticGlobalsSync = do
  putStrLn "resolve/static-globals-sync"
  let pureNames = Set.difference upstreamBaseEnvNames upstreamImpureOnlyNames
  unrestrictedRoot <- rootEnvNames unrestrictedPolicy
  pureRoot <- rootEnvNames purePolicy
  sequence
    [ runTest "binding accepts upstream's base environment" $
        assertSameNames "static globals" upstreamBaseEnvNames staticGlobalNames,
      runTest "pure evaluation drops upstream's impure-only constants" $
        assertEqual "impure-only" upstreamImpureOnlyNames impureOnlyGlobalNames
          `andThen` assertSameNames "pure scope" pureNames (rootScopeNames purePolicy),
      runTest "the root env binds exactly those names" $
        assertSameNames "root env" upstreamBaseEnvNames unrestrictedRoot
          `andThen` assertSameNames "pure root env" pureNames pureRoot,
      runTest "every root env name forces" $
        assertEqual
          "names that fail to force"
          []
          [ name
          | name <- Set.toList upstreamBaseEnvNames,
            evalNix ("builtins.seq " <> name <> " true") /= Right (VBool True)
          ],
      -- A program's names are interned before the strings its root
      -- environment binds, which upstream never interns, so they keep the
      -- order the program gives them.  It runs in a process of its own,
      -- whose symbol table nothing else has filled.
      emits
        "a program's names are interned before the strings its root environment binds"
        ("({ }: null) { a = 1; \"" <> currentSystemStr <> "\" = 2; }")
        ["error: function 'anonymous lambda' called with unexpected argument 'a'"],
      -- Upstream's base environment holds one value per primop, which
      -- every file reads, so sets copied out of builtins in two files hold
      -- the same values, and == takes each pair as equal without
      -- comparing the functions.
      runTestM "a builtin read in an imported file is the same value as in the importer" $ do
        tmpBase <- getTemporaryDirectory
        let dir = tmpBase </> "nova-nix-test-builtin-cells"
        bracket_
          (createDirectoryIfMissing True dir >> TIO.writeFile (dir </> "b.nix") "builtins")
          (removeDirectoryRecursive dir)
          $ do
            result <- evalNixIO dir "builtins.intersectAttrs { map = 1; } builtins == builtins.intersectAttrs { map = 1; } (import ./b.nix)"
            pure (assertRight "builtin-cells" result (assertEqual "builtin-cells" (VBool True)))
    ]
  where
    rootEnvNames policy = do
      Env envPtr <- builtinEnv policy 0 []
      tablePtr <- cenvNameTable envPtr
      Set.fromList <$> attrSetKeys (AttrSet (castPtr tablePtr))
    assertSameNames label expected actual =
      assertEqual
        (label <> ": (missing, extra)")
        ([], [])
        (Set.toList (Set.difference expected actual), Set.toList (Set.difference actual expected))

-- ---------------------------------------------------------------------------
-- Tests: variables are bound before evaluation (upstream's bindVars)
-- ---------------------------------------------------------------------------

-- | Assert that binding rejects a source for the named variable, before
-- anything is evaluated.
assertUnbound :: Text -> Text -> Text -> TestResult
assertUnbound label source name = case parseResult (parseNix PosixHost testBaseDir testOrigin (TE.encodeUtf8 source)) of
  Left (UndefinedVariable (UnboundVariable _ unbound) _) -> assertEqual label name unbound
  Left (SyntaxError _ syntax _) -> Fail (label <> ": did not parse: " <> T.pack (show syntax))
  Right parsed -> Fail (label <> ": bound, got " <> T.pack (show (parsedExpr parsed)))

-- | Assert that binding rejects a source for the named variable at the
-- position given.
assertUnboundAt :: Text -> Text -> SrcPos -> Text -> TestResult
assertUnboundAt label source pos name = case parseResult (parseNix PosixHost testBaseDir testOrigin (TE.encodeUtf8 source)) of
  Left (UndefinedVariable (UnboundVariable at unbound) _) -> assertEqual label (Just pos, name) (at, unbound)
  Left (SyntaxError _ syntax _) -> Fail (label <> ": did not parse: " <> T.pack (show syntax))
  Right parsed -> Fail (label <> ": bound, got " <> T.pack (show (parsedExpr parsed)))

-- | Assert that every variable in a source binds.
assertBinds :: Text -> Text -> TestResult
assertBinds label source = assertRight label (parseResult (parseNix PosixHost testBaseDir testOrigin (TE.encodeUtf8 source))) (const Pass)

-- | Upstream rejects a variable no scope binds and no @with@ could supply
-- while binding (nixexpr.cc, ExprVar::bindVars), wherever it sits; only a
-- name under a @with@ waits for evaluation.  Each expectation here is
-- nix-instantiate 2.33.2's.
testUndefinedVariables :: IO [Bool]
testUndefinedVariables = do
  putStrLn "resolve/undefined-variables"
  sequence
    [ runTest "an unbound variable in an unused let binding is rejected" $
        assertUnbound "unused-let" "let x = y; in 1" "y",
      runTest "an unbound variable on a branch not taken is rejected" $
        assertUnbound "untaken-branch" "if true then 1 else y" "y",
      runTest "tryEval has nothing to catch: binding fails first" $
        assertUnbound "tryEval" "builtins.tryEval (let x = y; in 1)" "y",
      runTest "the failure reads as upstream's" $
        assertEvalError "message" "builtins.tryEval (let x = y; in 1)" "undefined variable 'y'",
      -- The variable is reported at the position its name is written, as
      -- upstream's ExprVar holds it, an inherited name's at the name.
      runTest "an unbound variable is reported where its name is written" $
        assertUnboundAt "expression" "let a = 1; in a + b" (testPos 1 19) "b"
          `andThen` assertUnboundAt "lines" "{\n  a = 1;\n  b = y;\n}\n" (testPos 3 7) "y"
          `andThen` assertUnboundAt "inherited" "{ a = 1; inherit x; }" (testPos 1 18) "x"
          `andThen` assertUnboundAt "dynamic name" "{ ${x} = 1; }" (testPos 1 5) "x"
          -- The or a simple expression is called with is at the expression
          -- (CUR_POS of the expr_simple OR_KW rule in parser.y).
          `andThen` assertUnboundAt "or after a simple expression" "f: f or" (testPos 1 4) "or"
          `andThen` assertUnboundAt "or after an argument" "f: a: f (a) or" (testPos 1 9) "or",
      -- A variable the parser makes has no position, which upstream's
      -- printer passes over, so the report is the message alone: a search
      -- path's variables and the name of the builtin an operator calls.
      runTest "an unbound variable with no position is reported by its message alone" $
        assertEqual "report" "undefined variable 'x'" (renderSourceError (UndefinedVariable (UnboundVariable Nothing "x") "x")),
      -- The name of the builtin an operator calls binds as any variable,
      -- before the operands, as upstream's ExprCall::bindVars binds its
      -- function first.  The base environment binds every such builtin,
      -- so only names bound around the expression that lack it leave the
      -- name to a with, or with none undefined, at no position.
      runTest "an operator whose builtin the names bound around it lack calls what a with supplies, or fails on the name first" $
        assertEqual
          "with"
          (Right (EWith (ELit NixNull) (EApp (EApp (EWithVar "__sub") (ELit (NixInt 1))) (ELit (NixInt 2)))))
          (resolveVars (SymbolOrder compare) Set.empty (EWith (ELit NixNull) (EBinary OpSub (ELit (NixInt 1)) (ELit (NixInt 2)))))
          `andThen` assertEqual
            "undefined"
            (Left (UnboundVariable Nothing "__lessThan"))
            (resolveVars (SymbolOrder compare) Set.empty (EBinary OpLte (testVar "x1") (testVar "x2"))),
      -- Upstream's error printer follows the message with the position and
      -- the lines of source around it (printPosMaybe in error.cc).
      runTest "an unbound variable is reported with its position and the lines around it" $
        assertEqual
          "report"
          (Left "undefined variable 'y'\nat \x00ABstring\x00BB:3:7:\n     2|   a = 1;\n     3|   b = y;\n      |       ^\n     4| }")
          (either (Left . renderSourceError) (const (Right ())) (parseResult (parseNix PosixHost testBaseDir testOrigin "{\n  a = 1;\n  b = y;\n}"))),
      -- Upstream binds a set's and a let's bindings by their names'
      -- symbols, the sources of inherit (...) first and dynamic names last,
      -- and a set pattern's defaults by their formals' symbols.  name is
      -- interned as the evaluator starts, so it comes before zz.
      runTest "of several unbound variables, the one upstream binds first is reported" $
        assertUnbound "first" "let a = b; c = d; in 1" "b"
          `andThen` assertUnbound "set" "{ zz = x1; name = x2; }" "x2"
          `andThen` assertUnbound "rec" "rec { zz = x1; name = x2; }" "x2"
          `andThen` assertUnbound "let" "let zz = x1; name = x2; in 1" "x2"
          `andThen` assertUnbound "defaults" "({ zz ? x1, name ? x2 }: 1) { }" "x2"
          `andThen` assertUnbound "inherit source" "{ name = x2; inherit (y1) zz; }" "y1"
          `andThen` assertUnbound "dynamic" "{ ${toString \"d\"} = d1; zz = x2; }" "x2"
          `andThen` assertUnbound "inherited" "{ zz = x1; inherit name; }" "name"
          `andThen` assertUnbound "merged" "{ a.zz = x1; b = x3; a.name = x2; }" "x2"
          -- A formal is interned once its default is parsed, so b, whose
          -- name the default of a writes first, comes first.
          `andThen` assertUnbound "default naming a later formal" "({ a ? (b: x1), b ? x2 }: 1) { }" "x2"
          -- a > b is b < a upstream and a <= b is !(b < a), so their
          -- right operands are bound first; a select binds its default
          -- before its dynamic names.
          `andThen` assertUnbound "greater" "x1 > x2" "x2"
          `andThen` assertUnbound "at most" "x1 <= x2" "x2"
          `andThen` assertUnbound "less" "x1 < x2" "x1"
          `andThen` assertUnbound "at least" "x1 >= x2" "x1"
          -- The same where the comparison is the call of a binding.
          `andThen` assertUnbound "greater, calling a binding" "let __lessThan = a: b: true; in x1 > x2" "x2"
          `andThen` assertUnbound "at most, calling a binding" "let __lessThan = a: b: true; in x1 <= x2" "x2"
          `andThen` assertUnbound "select default" "{}.${x2} or x3" "x3"
          `andThen` assertUnbound "select default after two names" "{}.${x2}.${x3} or x4" "x4"
          `andThen` assertUnbound "has-attr" "{} ? ${x2}" "x2",
      runTest "a name under a with binds" $
        assertBinds "with-binds" "with {}; y",
      runTest "a name no with supplies fails when evaluated" $
        assertEvalError "with-eval" "with {}; y" "undefined variable 'y'",
      runTest "an unused binding may read a name only a with could supply" $
        assertEval "with-unused" "with {}; let x = y; in 1" (VInt 1),
      runTest "a with supplies a name a let binding reads" $
        assertEval "with-let" "with { y = 3; }; let x = y; in x" (VInt 3),
      runTest "a nested let shadows the enclosing one" $
        assertEval "let-shadow" "let y = 1; in let y = 2; x = y; in x" (VInt 2),
      runTest "a nested rec reads the enclosing rec" $
        assertEval "rec-nested" "rec { a = 1; b = rec { c = a; }.c; }.b" (VInt 1),
      runTest "a rec reading a name it does not define is rejected" $
        assertUnbound "rec-missing" "rec { a = b; }" "b",
      runTest "a lambda formal shadows a with" $
        assertEval "formal-over-with" "(x: with { x = 2; }; x) 1" (VInt 1),
      runTest "a formal default reads a sibling formal" $
        assertEval "formal-default" "({ a, b ? a }: b) { a = 3; }" (VInt 3),
      runTest "an unbound formal default is rejected" $
        assertUnbound "formal-default-unbound" "{ a ? b }: a" "b",
      runTest "inherit of an unbound name in a let is rejected" $
        assertUnbound "let-inherit" "let inherit x; in 1" "x",
      runTest "inherit of an unbound name in a set is rejected" $
        assertUnbound "set-inherit" "{ inherit x; }" "x",
      runTest "inherit of an unbound name in a rec is rejected" $
        assertUnbound "rec-inherit" "rec { inherit x; }" "x",
      runTest "inherit reads a name only a with supplies" $
        assertEval "with-inherit" "with { x = 5; }; rec { inherit x; }.x" (VInt 5),
      runTest "inherit under an empty with fails only when selected" $
        assertEvalError "with-inherit-missing" "with {}; { inherit x; }.x" "undefined variable 'x'",
      runTest "inherit in a rec reads the enclosing binding, not its own" $
        assertEval "rec-inherit-outer" "(x: rec { inherit x; y = x; }.y) 4" (VInt 4),
      runTest "inherit from an unbound source is rejected" $
        assertUnbound "inherit-from-unbound" "{ inherit (s) x; }" "s",
      runTest "inherit from selects lazily" $
        assertEval "inherit-from-lazy" "let s = {}; in builtins.attrNames { inherit (s) x; } == [ \"x\" ]" (VBool True),
      runTest "inherit from fails when the attribute is selected" $
        assertEvalFail "inherit-from-missing" "let s = {}; in { inherit (s) x; }.x",
      runTest "an inherit clause cannot repeat a name" $
        assertParseFail "inherit-repeat" "let x = 1; in { inherit x x; }",
      runTest "an inherit-from clause cannot repeat a name" $
        assertParseFail "inherit-from-repeat" "let s = { x = 1; }; in { inherit (s) x x; }",
      runTest "__curPos is upstream syntax, not a variable" $
        assertEval "curpos" "if false then __curPos else 1" (VInt 1),
      runTest "inherit in a static-key rec reads the enclosing rec" $
        assertEval "rec-inherit-static" "rec { q = 0; x = 1; y = rec { a = 1; inherit x; }; }.y.x" (VInt 1),
      runTest "a __-prefixed builtin on a branch not taken binds" $
        assertEval "prefixed-untaken" "if false then __typeOf 1 else 2" (VInt 2),
      runTest "a __-prefixed builtin is the builtin" $
        assertEval "prefixed-value" "__typeOf 1 == \"int\"" (VBool True),
      runTest "a global is not shadowed by a with" $
        assertEval "prefixed-over-with" "with { __typeOf = 1; }; __typeOf 2 == \"int\"" (VBool True),
      runTest "fetchMercurial binds as a builtin" $
        assertEval "fetchMercurial-binds" "builtins.typeOf fetchMercurial == \"lambda\"" (VBool True),
      runTest "calling fetchMercurial fails as a builtin nova-nix lacks" $
        assertEvalError "fetchMercurial-call" "fetchMercurial {}" "unknown builtin 'fetchMercurial'",
      runTest "pure evaluation leaves upstream's impure-only constants unbound" $
        assertEqual "pure-currentTime" (Left "undefined variable '__currentTime'") (evalNixWith purePolicy "if false then __currentTime else 1"),
      runTest "pure evaluation binds the other globals" $
        assertEqual "pure-typeOf" (Right (VInt 1)) (evalNixWith purePolicy "if false then __typeOf else 1")
    ]

-- | The same check for files: upstream binds each file as it parses it, so
-- an import fails on an unbound variable the importing code never reaches,
-- and @scopedImport@ binds its scope's names around the file.  The inherit
-- cases whose regression is a self-reference run here too.
testUndefinedVariablesIO :: IO [Bool]
testUndefinedVariablesIO = do
  putStrLn "resolve/undefined-variables-io"
  tmpBase <- getTemporaryDirectory
  let testDir = tmpBase </> "nova-nix-test-undefined-variables"
      branchFile = nixQuotedPath (testDir </> "branch.nix")
      scopedFile = nixQuotedPath (testDir </> "scoped.nix")
      scopedWithFile = nixQuotedPath (testDir </> "scoped-with.nix")
      expectError label source expected = do
        result <- evalNixIO testDir source
        runTest label $ case result of
          Left err -> assertEqual label expected err
          Right val -> Fail (label <> ": expected an error, got " <> T.pack (show val))
      -- An import that fails to bind fails with the message, the position,
      -- which names the file by the path the import read and so is checked
      -- by the file's name, and the lines of source around it.
      expectUnbound label source name file position excerpt = do
        result <- evalNixIO testDir source
        runTest label $ case result of
          Left err
            | message : at : excerptLines <- T.splitOn "\n" err,
              message == "undefined variable '" <> name <> "'",
              "at " `T.isPrefixOf` at,
              (T.pack file <> ":" <> position <> ":") `T.isSuffixOf` at ->
                assertEqual label excerpt excerptLines
          Left err -> Fail (label <> ": got " <> err)
          Right val -> Fail (label <> ": expected an error, got " <> T.pack (show val))
      branchExcerpt =
        [ "     1| { flag }:",
          "     2| if flag then 1 else unboundName",
          "      |                     ^",
          "     3| "
        ]
  bracket_
    ( do
        createDirectoryIfMissing True testDir
        TIO.writeFile (testDir </> "branch.nix") "{ flag }:\nif flag then 1 else unboundName\n"
        TIO.writeFile (testDir </> "scoped.nix") "if false then notInScope else fromScope\n"
        TIO.writeFile (testDir </> "scoped-with.nix") "with { fromScope = \"with\"; }; fromScope\n"
    )
    ( do
        exists <- doesDirectoryExist testDir
        when exists (removeDirectoryRecursive testDir)
    )
    $ sequence
      [ expectUnbound
          "an import fails on an unbound variable on a branch not taken, at its position"
          ("(import " <> branchFile <> ") { flag = true; }")
          "unboundName"
          "branch.nix"
          "2:21"
          branchExcerpt,
        expectUnbound
          "tryEval cannot catch an import that fails to bind"
          ("builtins.tryEval (import " <> branchFile <> ")")
          "unboundName"
          "branch.nix"
          "2:21"
          branchExcerpt,
        runTestIO
          "an import that is never forced does not fail"
          testDir
          ("let f = import " <> branchFile <> "; in 1")
          (VInt 1),
        expectUnbound
          "scopedImport binds against its scope"
          ("builtins.scopedImport { fromScope = 7; } " <> scopedFile)
          "notInScope"
          "scoped.nix"
          "1:15"
          [ "     1| if false then notInScope else fromScope",
            "      |               ^",
            "     2| "
          ],
        runTestIO
          "scopedImport scope names bind"
          testDir
          ("builtins.scopedImport { fromScope = 7; notInScope = 1; } " <> scopedFile)
          (VInt 7),
        runTestIO
          "a scopedImport scope name is not shadowed by a with"
          testDir
          ("builtins.scopedImport { fromScope = 7; } " <> scopedWithFile)
          (VInt 7),
        -- Evaluated where a self-reference is caught as infinite recursion
        -- rather than looping, which is what reading the inherited name
        -- from the rec's own scope would do.
        runTestIO
          "inherit in a dynamic-key rec reads the enclosing rec, not its own"
          testDir
          "rec { ${\"q\" + \"\"} = 0; x = 1; y = rec { ${\"a\" + \"\"} = 1; inherit x; }; }.y.x"
          (VInt 1),
        expectError
          "inherit of a name no with supplies is undefined, not the rec's own"
          "with {}; rec { ${\"a\" + \"\"} = 1; inherit x; }.x"
          "undefined variable 'x'"
      ]

-- ---------------------------------------------------------------------------
-- Tests: byte-indexed string semantics
-- ---------------------------------------------------------------------------

-- | A file is lexed as its bytes, as upstream reads it (eval.cc,
-- @parseExprFromFile@ at 2.24.9): a string literal in one keeps a byte
-- that is not UTF-8.  A byte order mark selects UTF-16, read as its UTF-8,
-- or marks UTF-8.
testSourceBytesIO :: IO [Bool]
testSourceBytesIO = do
  putStrLn "parser/source-bytes-io"
  tmpDir <- getTemporaryDirectory
  let testDir = tmpDir </> "nova-nix-source-bytes-test"
      invalid = BS.pack [0x61, 0xFF, 0x62]
      named = "{ name = \"caf\233\"; }"
      name = VStr (TE.encodeUtf8 "caf\233") emptyContext
  bracket_
    ( do
        createDirectoryIfMissing True testDir
        BS.writeFile (testDir </> "invalid.nix") ("\"" <> invalid <> "\"")
        BS.writeFile (testDir </> "utf16le.nix") (BS.pack [0xFF, 0xFE] <> TE.encodeUtf16LE named)
        BS.writeFile (testDir </> "utf16be.nix") (BS.pack [0xFE, 0xFF] <> TE.encodeUtf16BE named)
        BS.writeFile (testDir </> "utf8mark.nix") (BS.pack [0xEF, 0xBB, 0xBF] <> TE.encodeUtf8 named)
    )
    ( do
        exists <- doesDirectoryExist testDir
        when exists (removeDirectoryRecursive testDir)
    )
    $ sequence
      [ runTestIO "a string literal in a file keeps a byte that is not UTF-8" testDir "import ./invalid.nix" (VStr invalid emptyContext),
        runTestIO "a UTF-16 LE file with a byte order mark is read" testDir "(import ./utf16le.nix).name" name,
        runTestIO "a UTF-16 BE file with a byte order mark is read" testDir "(import ./utf16be.nix).name" name,
        runTestIO "a UTF-8 file with a byte order mark is read" testDir "(import ./utf8mark.nix).name" name
      ]
