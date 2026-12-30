-- | Names that Windows keeps as they were written and finds in any case:
-- those of registry keys and values, of files and folders, and the entries of
-- @PATH@.
module Nix.Pc.AnyCase
  ( AnyCase (..),
    namesNoWindowsFile,
  )
where

import Data.Char (isControl, toUpper)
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

-- | Whether Windows gives no file a name: it holds a character that is not
-- for names, ends with a dot or a space, which Windows drops, or is a
-- device's, whatever follows its first dot.  Of the characters that separate
-- the parts of a path nothing is said.
namesNoWindowsFile :: Text -> Bool
namesNoWindowsFile name =
  T.any (\c -> isControl c || c `elem` ("<>\"|?*" :: String)) name
    || any (`T.isSuffixOf` name) [".", " "]
    || AnyCase (T.dropWhileEnd (== ' ') (T.takeWhile (/= '.') name)) `elem` deviceNames

deviceNames :: [AnyCase]
deviceNames =
  map AnyCase $
    ["CON", "PRN", "AUX", "NUL", "CONIN$", "CONOUT$"]
      <> [port <> T.singleton number | port <- ["COM", "LPT"], number <- "123456789\185\178\179"]
