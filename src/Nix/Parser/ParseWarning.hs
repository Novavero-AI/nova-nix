-- | What upstream's parser warns of as it reads a source.
--
-- Upstream prints a warning from the action of the rule that raises it
-- (parser.y), so a source has warned of what was read before a syntax
-- error or an undefined variable fails it.  The parser here is pure: it
-- hands its warnings back, in upstream's order, beside its outcome
-- ('Nix.Parser.Parse'), for its caller to report.
module Nix.Parser.ParseWarning
  ( ParseWarning (..),
    renderParseWarning,
  )
where

import Data.ByteString (ByteString)
import qualified Data.Text.Encoding as TE
import Nix.Expr.Print (printSrcPos)
import Nix.Expr.Types (SrcPos)

-- | A warning upstream's parser raises.
data ParseWarning
  = -- | A call of a simple expression with the variable @or@, written
    -- @e or@, as an argument, an element of a list or the default of a
    -- select: the position the expression starts at, and the source from
    -- there to the end of the @or@, each line break in it a line feed.
    -- Upstream reads @f a or@ as @f (a or)@ (the @expr_simple OR_KW@ rule
    -- of @expr_select@, parser.y) and warns that a later release will read
    -- it as @(f a) or@, @or@ being an identifier like any other
    -- (@ExprCall::warnIfCursedOr@ in nixexpr.cc, from 2.25.0).
    OrAsIdentifier !SrcPos !ByteString
  deriving (Eq, Show)

-- | A warning as upstream words it, after the @warning: @ a logger leads
-- it with: bytes, since the source it quotes is written as it is, a byte
-- with no UTF-8 reading included, as upstream writes it.
renderParseWarning :: ParseWarning -> ByteString
renderParseWarning (OrAsIdentifier at expression) =
  "at "
    <> TE.encodeUtf8 (printSrcPos at)
    <> ": This expression uses `or` as an identifier in a way that will change in a future Nix release.\n\
       \Wrap this entire expression in parentheses to preserve its current meaning:\n\
       \    ("
    <> expression
    <> ")\n\
       \Give feedback at https://github.com/NixOS/nix/pull/11121"
