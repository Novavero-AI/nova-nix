-- | Hand-rolled Nix language parser.
--
-- == How Nix parsing works
--
-- A @.nix@ file is a single expression. There is no top-level module
-- declaration, no import list, no @main@.  The file IS the expression.
--
-- @
-- -- default.nix
-- { pkgs ? import \<nixpkgs\> {} }:
-- pkgs.mkShell { buildInputs = [ pkgs.ghc ]; }
-- @
--
-- This is a lambda that takes an attribute set with a default, and
-- returns a call to @mkShell@. The whole file is one 'Expr'.
--
-- == Why hand-rolled
--
-- hnix used Megaparsec and it was 10x slower than C++ Nix (38% of runtime
-- in GC from parser allocations). We use a hand-rolled recursive descent
-- parser over a lexer that slices the source's bytes to minimize
-- allocations.
--
-- == Operator precedence (lowest to highest)
--
-- @
-- ->            (right)    implication
-- ||            (left)     logical or
-- &&            (left)     logical and
-- == !=         (none)     equality
-- \< \> \<= \>=      (none)     comparison
-- //            (right)    attribute set merge
-- !             (prefix)   logical not
-- ++ (list)     (right)    list concatenation
-- + -           (left)     addition, subtraction
-- * /           (left)     multiplication, division
-- -             (prefix)   arithmetic negation
-- f x           (left)     function application
-- e.a           (left)     attribute selection
-- @
--
-- == Lifecycle
--
-- Parsing is pure, and reads the C data layer only through the symbol
-- table it is given: a session's ('Nix.Eval.sessionNames'), which it
-- reads only while that session lasts, or a new evaluator's
-- ('startupNames'), which is no more than a list.  So a parse into a new
-- evaluator's table runs in an evaluation session or outside one, and one
-- into a session's runs within it.  Evaluating the resulting 'Expr' runs
-- in a session ('Nix.Eval.IO.withEvalSession').
module Nix.Parser
  ( -- * Parsing
    parseNix,
    parseNixWithScope,
    parseNixInScope,

    -- * Line endings
    lfLineEndings,

    -- * Symbol tables
    InternedNames (..),
    startupNames,

    -- * Parses
    Parse (..),
    ParseWarning (..),
    renderParseWarning,

    -- * Parsed source
    ParsedSource,
    parsedExpr,
    parsedNames,

    -- * Origins
    SourceOrigin (..),

    -- * Errors
    SourceError (..),
    sourceErrorIn,
    renderSourceError,
    ParseError (..),
  )
where

import Data.Bifunctor (first)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import Data.Containers.ListUtils (nubOrd)
import Data.Function (on)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word32, Word8)
import Nix.ErrorText (codeLines)
import Nix.Eval.Policy (EvalPolicy, unrestrictedPolicy)
import Nix.Eval.StartupSymbols (startupSymbols)
import Nix.Expr.ClosureTrim (trimClosures)
import Nix.Expr.Print (printSrcPos)
import Nix.Expr.Resolve (SymbolOrder (..), UnboundVariable (..), resolveRelativePaths, resolveVars, resolveVarsIn, staticGlobalNames, undefinedVariableMessage)
import Nix.Expr.Types (Expr, SourceOrigin (..), SrcPos (..), sourceName)
import Nix.Host (Host (..))
import Nix.Parser.Expr (parseTopLevel)
import Nix.Parser.Internal (InternedNames (..), ParseState (..), runParser, statePlace)
import Nix.Parser.Lexer (positionAfter, tokenize)
import Nix.Parser.ParseError (ParseError (..), renderParseError)
import Nix.Parser.ParseWarning (ParseWarning (..), renderParseWarning)

-- | What parsing a source gives: the warnings upstream's parser prints
-- as it reads the source, in its order, and the parsed source or why
-- there is none.  The warnings stand apart from the outcome because
-- upstream has printed each by the time a source fails: one that stops
-- at a syntax error or an undefined variable has warned of what was read
-- before it, and a caller reports them whichever the outcome is.  A
-- source the lexer refuses warns of nothing: the lexer here reads the
-- whole source before the parser starts, where upstream's reads a token
-- as its parser asks for one.
data Parse = Parse
  { -- | What the source warns of, in the order upstream prints it.
    parseWarnings :: ![ParseWarning],
    -- | The parsed source, or why there is none.
    parseResult :: !(Either SourceError ParsedSource)
  }
  deriving (Show)

-- | Source the parser has read: its expression, and the names in it in
-- the order upstream's parser interns them (its @symbols.create@ calls,
-- parser.y at 2.24.9).  A symbol's order is the order it was interned in,
-- and a set holds its attributes in symbol order, so interning these
-- before the expression compiles ('Nix.Eval.evalParsed') stores a set's
-- attributes in upstream's order.  The compiler alone could not: it never
-- interns the name of a variable bound in scope, and the parser has merged
-- the bindings of one attribute path written in several places.
data ParsedSource = ParsedSource ![Text] !Expr
  deriving (Show)

-- | The expression the source parsed to, its variables bound.
parsedExpr :: ParsedSource -> Expr
parsedExpr (ParsedSource _ expr) = expr

-- | Every name the parse met where upstream's parser interns one, in the
-- order it interns them, repeats included.
parsedNames :: ParsedSource -> [Text]
parsedNames (ParsedSource names _) = names

-- | Why source text did not become an expression to evaluate.
data SourceError
  = -- | The text is not a Nix expression: where it came from, the error,
    -- and the source as the lexer read it, which the error's position is
    -- in.
    SyntaxError !SourceOrigin !ParseError !ByteString
  | -- | A variable that no enclosing scope binds and no enclosing @with@
    -- could supply, and the source as the lexer read it, which its
    -- position is in.  Upstream raises this while binding variables,
    -- before evaluating anything, so it fails the expression wherever the
    -- variable sits, and @builtins.tryEval@ cannot catch it.
    UndefinedVariable !UnboundVariable !ByteString
  deriving (Eq, Show)

-- | A source error as one of the origin given, for a message that names the
-- source otherwise than its positions do.
sourceErrorIn :: SourceOrigin -> SourceError -> SourceError
sourceErrorIn origin sourceError = case sourceError of
  SyntaxError _ err source -> SyntaxError origin err {peFile = sourceName origin} source
  UndefinedVariable (UnboundVariable at name) source -> UndefinedVariable (UnboundVariable (moved <$> at) name) source
  where
    moved (SrcPos _ line column) = SrcPos origin line column

-- | A source error as it is reported under its @error: @ lead, as
-- upstream's error printer reports one: its message, then its position
-- and the lines of source around it (@printPosMaybe@ in error.cc at
-- 2.36.0, 'codeLines').  A syntax error's message and position are laid
-- out as 'renderParseError' lays them out, and an undefined variable with
-- no position is its message alone.
renderSourceError :: SourceError -> Text
renderSourceError (SyntaxError origin err source) =
  T.intercalate "\n" (renderParseError err : codeLines (SrcPos origin (peLine err) (peCol err)) source)
renderSourceError (UndefinedVariable (UnboundVariable at name) source) =
  T.intercalate "\n" (undefinedVariableMessage name : maybe [] placed at)
  where
    placed pos = ("at " <> printSrcPos pos <> ":") : codeLines pos source

-- | Parse a Nix expression from source bytes, as the first parse of a new
-- evaluator under the default policy, whose symbol table holds the names
-- it interns as it starts ('startupNames'), and bind its variables
-- against the root environment's names under that policy
-- ('staticGlobalNames').
--
-- The input is the full file contents, as read from disk: a leading byte
-- order mark is read as 'sourceUtf8' describes.  The host, which
-- 'Nix.Host.currentHost' names for the system the source is read on, decides
-- what follows.  On 'WindowsHost' each CRLF and each bare CR is read as
-- an LF ('lfLineEndings'), so a file written with Windows line endings
-- parses, evaluates and hashes as its LF copy does.  On 'PosixHost' every
-- other byte is lexed as it is, so a string literal's bytes are its value's
-- and an indented string keeps each CR, as upstream's does.  The origin
-- names the source in error messages and decides what the positions
-- recorded in it report: a 'SourceFile' position names the file, as
-- upstream's do for a file it parses, and a 'SourceText' or 'SourceStdin'
-- one names none, as upstream's do for an @--expr@ string or standard
-- input.
--
-- The base directory is what relative path literals resolve against, and it
-- is an argument here rather than something the evaluator supplies later
-- because a path literal names a location relative to the file it was
-- written in.  By the time a value is forced the evaluator can be evaluating
-- a different file, and a literal that resolved against that one would name
-- a file its author never wrote.  Upstream resolves in its parser for the
-- same reason.  Pass the directory holding the file; for source with no file
-- behind it (@--expr@, standard input) pass the working directory, which is
-- what upstream parses against.
parseNix :: Host -> FilePath -> SourceOrigin -> ByteString -> Parse
parseNix host = parseNixWithScope host (startupNames unrestrictedPolicy) staticGlobalNames

-- | 'parseNix' into the symbol table the evaluator holds as the parse
-- begins, and against the names the environment the source is evaluated
-- in binds, which is upstream's @parse@ given its evaluator and a static
-- environment.  The table orders the names a merge of two set literals
-- reads, so it decides which of two duplicates there is refused: an
-- evaluation session's table as it stands ('Nix.Eval.sessionNames'),
-- whose names include those interned by whatever it parsed and evaluated
-- before.  The names are the root environment's under the policy in force
-- ('Nix.Builtins.rootScopeNames').  Every one binds like a global, so a
-- @with@ in the source cannot shadow it.
parseNixWithScope :: Host -> InternedNames -> Set Text -> FilePath -> SourceOrigin -> ByteString -> Parse
parseNixWithScope host interned globals = parsedWith host interned (`resolveVars` globals)

-- | 'parseNixWithScope' with a @scopedImport@ scope's attributes over the
-- root environment's names, which upstream binds in a static environment
-- of their own over the base one ('resolveVarsIn').
parseNixInScope :: Host -> InternedNames -> Set Text -> Set Text -> FilePath -> SourceOrigin -> ByteString -> Parse
parseNixInScope host interned scope globals = parsedWith host interned (\order -> resolveVarsIn order scope globals)

-- | Parse source bytes into the symbol table given and bind its variables
-- with @resolve@, given the order of the names' symbols in that table once
-- the parse has interned its own.
parsedWith :: Host -> InternedNames -> (SymbolOrder -> Expr -> Either UnboundVariable Expr) -> FilePath -> SourceOrigin -> ByteString -> Parse
parsedWith host interned resolve baseDir origin source = case lexed of
  Left err -> Parse [] (Left err)
  Right (utf8, tokens) ->
    let st = ParseState {psTokens = tokens, psOrigin = origin, psSource = utf8, psInterned = interned, psNames = [], psWarnings = [], psFirstNoted = Map.empty}
        (warnings, parsed) = runParser parseTopLevel st
     in Parse warnings $ do
          (expr, final) <- first (syntaxError utf8) parsed
          resolved <- first (`UndefinedVariable` utf8) (resolve (SymbolOrder (compare `on` statePlace final)) expr)
          pure (ParsedSource (reverse (psNames final)) (resolveRelativePaths baseDir (trimClosures resolved)))
  where
    syntaxError utf8 err = SyntaxError origin err utf8
    lexed = do
      utf8 <- hostLineEndings host <$> sourceUtf8 origin source
      tokens <- first (syntaxError utf8) (tokenize (sourceName origin) utf8)
      pure (utf8, tokens)

-- | The names a new evaluator's symbol table holds under a policy before
-- it parses anything ('startupSymbols'), as an evaluation session's table
-- holds them when it starts ('Nix.Eval.Arena.arenaInit').
startupNames :: EvalPolicy -> InternedNames
startupNames policy = InternedNames (`Map.lookup` places)
  where
    places = Map.fromList (zip (nubOrd (startupSymbols policy)) [1 :: Word32 ..])

-- ---------------------------------------------------------------------------
-- Encoding and line endings
-- ---------------------------------------------------------------------------

-- | The source as the lexer reads it: UTF-8 bytes.  A leading byte order
-- mark decides the encoding, and nothing else does:
--
-- * @FF FE@ is UTF-16 LE (what PowerShell's @>@ writes) and @FE FF@ is
--   UTF-16 BE, either transcoded to UTF-8
-- * @EF BB BF@ is UTF-8, the mark dropped
-- * no mark is UTF-8, every byte kept, a malformed sequence included
--
-- Upstream recognizes no mark: it lexes a file's bytes as they are
-- (@EvalState::parseExprFromFile@, eval.cc at 2.24.9), so a file opening
-- with one fails to parse there.  Reading them is for the Windows tools
-- that write them.
sourceUtf8 :: SourceOrigin -> ByteString -> Either SourceError ByteString
sourceUtf8 origin bytes
  | Just body <- BS.stripPrefix utf16LeMark bytes = utf16ToUtf8 LittleEndian origin body
  | Just body <- BS.stripPrefix utf16BeMark bytes = utf16ToUtf8 BigEndian origin body
  | Just body <- BS.stripPrefix utf8Mark bytes = Right body
  | otherwise = Right bytes

-- | The byte order marks 'sourceUtf8' reads.
utf16LeMark, utf16BeMark, utf8Mark :: ByteString
utf16LeMark = BS.pack [0xFF, 0xFE]
utf16BeMark = BS.pack [0xFE, 0xFF]
utf8Mark = BS.pack [0xEF, 0xBB, 0xBF]

-- | The source as the lexer reads it on a host: its line endings read as
-- LFs on 'WindowsHost' ('lfLineEndings'), and untouched on 'PosixHost'.
hostLineEndings :: Host -> ByteString -> ByteString
hostLineEndings PosixHost = id
hostLineEndings WindowsHost = lfLineEndings

-- | A source with each CRLF and each bare CR read as one LF.  Windows
-- editors and Git for Windows' @core.autocrlf@ write CRLF.  A lexer that
-- keeps those CRs, as upstream's does in an indented string, gives a
-- builder phase a CR at the end of every line, which bash refuses, and
-- gives the file different derivation hashes from its LF copy.
--
-- The result holds no CR, so reading it again changes nothing, and it has
-- one LF for each line ending the lexer counts a position by (an LF, a
-- CRLF taken whole, and a bare CR).  A source with no CR is returned as it
-- is, uncopied.
lfLineEndings :: ByteString -> ByteString
lfLineEndings source
  | BC.elem '\r' source = BS.concat (chunks source)
  | otherwise = source
  where
    -- The source up to each CR, then an LF where the CR is not already
    -- the first half of a CRLF, whose LF the next chunk starts with.
    chunks rest = case BC.elemIndex '\r' rest of
      Nothing -> [rest]
      Just at
        | "\n" `BS.isPrefixOf` afterCr -> line : chunks afterCr
        | otherwise -> line : "\n" : chunks afterCr
        where
          (line, fromCr) = BS.splitAt at rest
          afterCr = BS.drop 1 fromCr

-- | Which byte of a UTF-16 code unit comes first.
data ByteOrder = LittleEndian | BigEndian

-- | A UTF-16 body as UTF-8.  An unpaired surrogate and an odd final byte
-- have no UTF-8 spelling, and replacing either would change the source, so
-- each is a syntax error at the character it stands at: the end of the
-- UTF-8 before it, positioned by the lexer ('positionAfter'), which is
-- the source the error holds.
utf16ToUtf8 :: ByteOrder -> SourceOrigin -> ByteString -> Either SourceError ByteString
utf16ToUtf8 order origin = go mempty
  where
    go !built units = case codeUnit units of
      Nothing
        | BS.null units -> Right (utf8Of built)
        | otherwise -> malformed built "UTF-16 source with an odd number of bytes"
      Just (unit, rest)
        | isHighSurrogate unit,
          Just (low, afterPair) <- codeUnit rest,
          isLowSurrogate low ->
            go (built <> utf8CodePoint (surrogatePair unit low)) afterPair
        | isSurrogate unit -> malformed built "unpaired UTF-16 surrogate"
        | otherwise -> go (built <> utf8CodePoint unit) rest
    codeUnit bytes = do
      (leading, afterLeading) <- BS.uncons bytes
      (trailing, afterTrailing) <- BS.uncons afterLeading
      pure $ case order of
        LittleEndian -> (widen trailing `shiftL` 8 .|. widen leading, afterTrailing)
        BigEndian -> (widen leading `shiftL` 8 .|. widen trailing, afterTrailing)
    widen :: Word8 -> Word32
    widen = fromIntegral
    utf8Of = BL.toStrict . BB.toLazyByteString
    malformed built message =
      let before = utf8Of built
          (line, col) = positionAfter before
       in Left (SyntaxError origin ParseError {peFile = sourceName origin, peLine = line, peCol = col, peMessage = message} before)

-- | UTF-16 surrogates: a high one (D800-DBFF) followed by a low one
-- (DC00-DFFF) spells one code point past U+FFFF.
isHighSurrogate, isLowSurrogate, isSurrogate :: Word32 -> Bool
isHighSurrogate unit = unit >= 0xD800 && unit < 0xDC00
isLowSurrogate unit = unit >= 0xDC00 && unit < 0xE000
isSurrogate unit = unit >= 0xD800 && unit < 0xE000

-- | The code point a high and a low surrogate spell.
surrogatePair :: Word32 -> Word32 -> Word32
surrogatePair high low = 0x10000 + (high - 0xD800) `shiftL` 10 + (low - 0xDC00)

-- | The UTF-8 bytes of a code point below U+110000 that is not a
-- surrogate, which is every one 'utf16ToUtf8' spells.
utf8CodePoint :: Word32 -> BB.Builder
utf8CodePoint point
  | point < 0x80 = BB.word8 (fromIntegral point)
  | point < 0x800 = lead 0xC0 6 <> continuation 0
  | point < 0x10000 = lead 0xE0 12 <> continuation 6 <> continuation 0
  | otherwise = lead 0xF0 18 <> continuation 12 <> continuation 6 <> continuation 0
  where
    lead marker bits = BB.word8 (marker .|. fromIntegral (point `shiftR` bits))
    continuation bits = BB.word8 (0x80 .|. (fromIntegral (point `shiftR` bits) .&. 0x3F))
