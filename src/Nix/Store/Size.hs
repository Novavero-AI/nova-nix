-- | A size as upstream Nix writes one where it tells a user how much the
-- store holds or freed: a number of bytes to one decimal place in a
-- binary unit, so a collection that freed 1536 bytes says @1.5 KiB@ and
-- one that freed three GiB says @3.0 GiB@.
module Nix.Store.Size
  ( renderSize,
  )
where

import Data.Foldable (find)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T

-- | A number of bytes as upstream writes a size: to one decimal place in
-- KiB, MiB, GiB and the units after them, up to YiB, in the first unit in
-- which the size's whole number of units is 1024 or less, so @1048576@ is
-- @1024.0 KiB@ and @1049600@ is @1.0 MiB@.  A size under 1 KiB is written
-- in KiB too (@100@ is @0.1 KiB@).
--
-- The bytes are made a double before they are divided, as upstream makes
-- them, so a size past 2^53 bytes is rounded to 53 bits first, and the
-- quotient is rounded to one place as C's @printf@ rounds it: its exact
-- binary value, a tie to the even digit (@256@ is @0.2 KiB@, @768@ is
-- @0.8 KiB@).  A negative size keeps its sign, even where it rounds to
-- nothing (@-40@ is @-0.0 KiB@).
renderSize :: Integer -> Text
renderSize bytes = sign <> T.pack (show whole) <> "." <> T.pack (show tenth) <> " " <> T.singleton letter <> "iB"
  where
    (letter, unit) = sizeUnit (abs bytes)
    scaled = toRational (fromInteger bytes :: Double) / toRational unit
    sign = if scaled < 0 then "-" else ""
    -- Rounding a Rational sends a tie to the even integer.
    (whole, tenth) = round (abs scaled * 10) `quotRem` (10 :: Integer)

-- | The unit a size of the magnitude given is written in: its letter and
-- its bytes.
sizeUnit :: Integer -> (Char, Integer)
sizeUnit magnitude = fromMaybe (NE.last sizeUnits) (find fits sizeUnits)
  where
    fits (_, unit) = magnitude `div` unit <= unitStep

-- | The units a size is written in, smallest first: each 'unitStep' times
-- the one before it.
sizeUnits :: NonEmpty (Char, Integer)
sizeUnits = NE.zip ('K' :| "MGTPEZY") (NE.iterate (* unitStep) unitStep)

-- | The ratio of each unit to the one before it, and the most of a unit a
-- size is written in before the next unit is taken.
unitStep :: Integer
unitStep = 1024
