-- | Text measured in UTF-16 code units, the unit Windows counts the length
-- of a string in: a character past U+FFFF is two units, a surrogate pair,
-- and any other is one.
module Nix.Utf16
  ( utf16Length,
    takeUtf16,
  )
where

import Data.Char (ord)
import Data.Text (Text)
import qualified Data.Text as T

-- | How many UTF-16 code units the text takes.
utf16Length :: Text -> Int
utf16Length = T.foldl' (\units char -> units + utf16Units char) 0

-- | The longest prefix of the text that takes at most a number of UTF-16
-- code units.  It ends between characters, so a surrogate pair is never
-- split.
takeUtf16 :: Int -> Text -> Text
takeUtf16 limit text = T.take (length (takeWhile (<= limit) running)) text
  where
    running = scanl1 (+) (map utf16Units (T.unpack text))

-- | How many UTF-16 code units a character takes.
utf16Units :: Char -> Int
utf16Units char
  | ord char > lastBasicPlane = 2
  | otherwise = 1

-- | The last code point a single UTF-16 unit holds.
lastBasicPlane :: Int
lastBasicPlane = 0xFFFF
