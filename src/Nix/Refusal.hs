-- | Why nova-nix refuses to read what it is given, kept apart from the
-- words that say it.  Upstream's words for some refusals depend on a
-- configuration: what needs an experimental feature is refused as that
-- feature is off.  A parser holds no configuration, so it says why, and the
-- code that holds one, or knows it has none, words it ('refusalText').
module Nix.Refusal
  ( Refusal (..),
    refusalText,
  )
where

import Data.Text (Text)
import Nix.ExperimentalFeature (ExperimentalFeature, featureName, missingFeatureMessage)

-- | Why something is refused.
data Refusal
  = -- | A hash algorithm upstream does not know.
    UnknownAlgo !Text
  | -- | What needs an experimental feature nova-nix does not implement,
    -- with what upstream says of the need, when it says anything.
    NeedsFeature !ExperimentalFeature !(Maybe Text)
  | -- | Anything else, in the words it is refused with, which do not depend
    -- on a configuration.
    Stated !Text
  deriving (Eq, Show)

-- | The words of a refusal, as upstream says it with every experimental
-- feature off.
refusalText :: Refusal -> Text
refusalText (UnknownAlgo algo) = "unknown hash algorithm '" <> algo <> "', expect 'blake3', 'md5', 'sha1', 'sha256', or 'sha512'"
refusalText (NeedsFeature feature reason) = missingFeatureMessage (featureName feature) reason
refusalText (Stated message) = message
