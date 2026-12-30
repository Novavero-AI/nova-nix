-- | The words of a list written as one string, a setting's or a derivation
-- attribute's, as upstream's @tokenizeString@ cuts it by default: at spaces,
-- tabs, newlines and carriage returns, and at nothing else that looks like
-- space (a form feed, a vertical tab, a non-ASCII space).
module Nix.Tokens
  ( tokens,
    trimSeparators,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC

-- | The runs of bytes between separators, in order, none of them empty.
tokens :: ByteString -> [ByteString]
tokens = filter (not . BS.null) . BC.splitWith isSeparator

-- | A value without the separators around it; one inside it stays.
trimSeparators :: ByteString -> ByteString
trimSeparators = BC.dropWhileEnd isSeparator . BC.dropWhile isSeparator

isSeparator :: Char -> Bool
isSeparator = (`BC.elem` " \t\n\r")
