-- | Names that Windows keeps as they were written and finds in any case:
-- those of registry keys and values, of files and folders, and the entries of
-- @PATH@.
module Nix.Pc.AnyCase
  ( AnyCase (..),
  )
where

import Data.Char (toUpper)
import Data.Ord (comparing)
import Data.Text (Text)
import qualified Data.Text as T

-- | A name, equal to every other that differs from it in case alone.  The
-- case of a letter is Unicode's, a character at a time, where Windows reads
-- it from a table of its own, which has no entry for some newer letters.
newtype AnyCase = AnyCase
  { -- | The name as it was written.
    anyCaseText :: Text
  }
  deriving (Show)

instance Eq AnyCase where
  left == right = upperCase left == upperCase right

instance Ord AnyCase where
  compare = comparing upperCase

upperCase :: AnyCase -> Text
upperCase (AnyCase name) = T.map toUpper name
