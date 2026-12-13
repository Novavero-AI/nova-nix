-- | Shared parse error type used by both lexer and parser.
module Nix.Parser.ParseError
  ( ParseError (..),
    renderParseError,
  )
where

import Data.Text (Text)
import qualified Data.Text as T

-- | A parse error with position and message.
data ParseError = ParseError
  { peFile :: !Text,
    peLine :: !Int,
    peCol :: !Int,
    peMessage :: !Text
  }
  deriving (Eq, Show)

-- | A parse error as upstream's error printer reports one: the message,
-- then its position on a line of its own, as
-- @at \<origin\>:\<line\>:\<column\>:@ (error.cc).  The origin is the source's
-- name ('peFile').  The printer of a failure indents the second line under
-- the first ('Nix.Eval.IO.renderEvalFailure').
renderParseError :: ParseError -> Text
renderParseError err =
  peMessage err <> "\nat " <> peFile err <> ":" <> T.pack (show (peLine err)) <> ":" <> T.pack (show (peCol err)) <> ":"
