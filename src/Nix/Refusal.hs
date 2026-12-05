-- | Why nova-nix refuses to read what it is given, kept apart from the
-- words that say it.  The words of some refusals depend on a configuration:
-- what needs an experimental feature is refused in upstream's words when
-- the feature is off, and, when it is on and nova-nix does not implement
-- it, in nova-nix's own.  A parser holds no configuration, so it says why,
-- and the code that holds one, or knows it has none, words it
-- ('refusalText').
module Nix.Refusal
  ( Refusal (..),
    refusalText,
  )
where

import Data.Text (Text)
import Nix.ExperimentalFeature (ExperimentalFeature, FeatureSet, featureEnabled, featureName, missingFeatureMessage, unimplementedFeatureMessage)

-- | Why something is refused.
data Refusal
  = -- | A hash algorithm upstream does not know.
    UnknownAlgo !Text
  | -- | What needs an experimental feature, with what upstream says of the
    -- need, when it says anything.  A feature that is on is refused as one
    -- nova-nix does not implement, so a refusal for a feature that nova-nix
    -- does implement is raised only while that feature is off.
    NeedsFeature !ExperimentalFeature !(Maybe Text)
  | -- | Anything else, in the words it is refused with, which do not depend
    -- on a configuration.
    Stated !Text
  deriving (Eq, Show)

-- | The words of a refusal under the features a configuration enables, as
-- upstream says it when the feature a refusal needs is off.  A reader that
-- holds no configuration passes no features, and so words each refusal as
-- upstream does with every feature off.
refusalText :: FeatureSet -> Refusal -> Text
refusalText _ (UnknownAlgo algo) = "unknown hash algorithm '" <> algo <> "', expect 'blake3', 'md5', 'sha1', 'sha256', or 'sha512'"
refusalText features (NeedsFeature feature reason)
  | featureEnabled feature features = unimplementedFeatureMessage feature
  | otherwise = missingFeatureMessage (featureName feature) reason
refusalText _ (Stated message) = message
