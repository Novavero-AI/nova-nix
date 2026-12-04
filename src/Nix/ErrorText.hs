-- | Pieces of the text upstream prints around an error's message.
--
-- An error prints after an @error: @ prefix.  A failure that carries lines
-- of context prints each of them after an ellipsis and a space, above its
-- message.
module Nix.ErrorText
  ( -- * The error line
    errorPrefix,

    -- * Lines of context
    traceMarker,
  )
where

import Data.Text (Text)

-- | What upstream prints before an error's message.
errorPrefix :: Text
errorPrefix = "error: "

-- | What starts a line of an error's context: the horizontal ellipsis and
-- the space upstream follows it with.
traceMarker :: Text
traceMarker = "\x2026 "
