-- | The byte ranges of an archive that one part of it takes, kept so that
-- no byte belongs to two parts.
--
-- A zip archive is a sequence of parts, each taking a range of its bytes:
-- an entry's local header and data, the central directory, and the end
-- records.  A reader that adds each part to a t'Cover' as it reaches it
-- finds an archive whose parts overlap, such as two entries that share a
-- local header or an entry whose data holds another's header, which is how
-- a zip bomb lets a small archive expand into a large tree.
module Nix.Fetch.Cover
  ( -- * Ranges
    Span,
    spanOf,

    -- * Covers
    Cover,
    emptyCover,
    coverAdd,
  )
where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Numeric.Natural (Natural)

-- | The bytes from an offset on, as many as a length says.  A length is
-- never negative, so no range ends before it begins, and one of length
-- zero takes no bytes.  The offset is an 'Integer', since an offset and a
-- size an archive gives are each 64 bits wide and their sum must not wrap.
data Span = Span !Integer !Natural
  deriving (Eq, Show)

-- | The range that starts at an offset and takes the number of bytes
-- given.
spanOf :: Integer -> Natural -> Span
spanOf = Span

-- | Ranges no two of which share a byte, each by where it starts and where
-- it ends.
newtype Cover = Cover (Map Integer Integer)

-- | A cover of no bytes.
emptyCover :: Cover
emptyCover = Cover Map.empty

-- | The cover with a range added, or nothing when the range takes a byte
-- that one already in the cover takes.  A range that ends where another
-- begins does not overlap it, and a range of no bytes overlaps nothing and
-- adds nothing.
--
-- The ranges in a cover never overlap, so only the one nearest before the
-- new range's start and the one nearest after it can reach into it.
coverAdd :: Span -> Cover -> Maybe Cover
coverAdd (Span begin size) (Cover taken)
  | size == 0 = Just (Cover taken)
  | reachesInto || reachedBy = Nothing
  | otherwise = Just $! Cover (Map.insert begin end taken)
  where
    end = begin + toInteger size
    reachesInto = maybe False ((> begin) . snd) (Map.lookupLE begin taken)
    reachedBy = maybe False ((< end) . fst) (Map.lookupGT begin taken)
