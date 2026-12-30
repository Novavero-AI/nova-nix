-- | What the refusal of a name that is not there adds: the names that are
-- there and are spelled nearly the same, in upstream's words.
module Nix.Suggestion
  ( didYouMean,
    alternatives,
    editDistance,
  )
where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.ErrorText (escapedControls)

-- | The question whether another name was meant, given each name that was not
-- found with the names there are where it was looked for.  It offers at most
-- five, the nearest first, and none that is more than two edits away.
didYouMean :: [(Text, [Text])] -> Maybe Text
didYouMean missing = question . fmap snd <$> NE.nonEmpty (take mostOffered (Set.toAscList near))
  where
    near =
      Set.fromList
        [ (distance, name)
        | (asked, names) <- missing,
          let editsTo = editDistance (TE.encodeUtf8 asked) . TE.encodeUtf8,
          name <- names,
          let distance = editsTo name,
          distance <= farthestOffered
        ]
    question offered = "Did you mean " <> oneOf offered <> alternatives offered <> "?"
    oneOf offered = case offered of
      _ :| [] -> ""
      _ -> "one of "
    mostOffered = 5
    farthestOffered = 2

-- | Alternatives as a sentence lists them: @a, b or c@.  They are names that
-- a flake may have made up ('escapedControls').
alternatives :: NonEmpty Text -> Text
alternatives choices = case (NE.init shown, NE.last shown) of
  ([], only) -> only
  (others, final) -> T.intercalate ", " others <> " or " <> final
  where
    shown = escapedControls <$> choices

-- | How many bytes have to be put in, taken out or replaced to make the second
-- string of the first.
editDistance :: ByteString -> ByteString -> Int
editDistance from to = NE.last (BS.foldl' nextRow (0 :| [1 .. BS.length to]) from)
  where
    -- A row holds the distance of what was read of the first string to each
    -- start of the second, the shortest first.
    nextRow (toNothing :| above) byte = evaluated (NE.scanl nearest (toNothing + 1) (zip3 (BS.unpack to) (toNothing : above) above))
      where
        nearest before (other, diagonal, over) = min (1 + min before over) (if other == byte then diagonal else diagonal + 1)
    -- A row with every distance in it worked out, so that no row waits for
    -- the ones before it.
    evaluated row = foldl' (flip seq) row row
