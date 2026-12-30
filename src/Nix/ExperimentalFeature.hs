-- | Upstream's experimental features: the names its
-- @experimental-features@ setting takes, the set a configuration enables,
-- and the refusals of what needs a feature: upstream's when it is off, and
-- nova-nix's own when it is on.
--
-- A feature is one upstream knows by name; a name it does not know is
-- dropped from the set with a warning, as upstream's setting drops it.
-- nova-nix implements few of them: a feature turned on is held whatever
-- nova-nix does with it, so a check reads the set as upstream's would.
module Nix.ExperimentalFeature
  ( -- * Features
    ExperimentalFeature,
    featureName,
    flakesFeature,
    fetchTreeFeature,
    nixCommandFeature,
    verifiedFetchesFeature,
    caDerivationsFeature,
    impureDerivationsFeature,
    dynamicDerivationsFeature,
    gitHashingFeature,
    blake3HashesFeature,

    -- * Sets
    FeatureSet,
    noFeatures,
    featureEnabled,
    parseFeatures,
    replaceFeatures,
    addFeatures,
    featureSetWarnings,

    -- * Refusals
    requireFeature,
    missingFeatureMessage,
    unimplementedFeatureMessage,
  )
where

import Data.ByteString (ByteString)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Data.Text.Encoding.Error (lenientDecode)
import Nix.Tokens (tokens)

-- | A feature upstream knows, by its name.  The constructor is not
-- exported: a feature is one of 'knownFeatureNames'.
newtype ExperimentalFeature = ExperimentalFeature Text
  deriving (Eq, Ord, Show)

-- | A feature's name, as the setting spells it.
featureName :: ExperimentalFeature -> Text
featureName (ExperimentalFeature name) = name

-- | The names of the experimental features nova-nix knows, which are the
-- ones upstream defines.
knownFeatureNames :: Set Text
knownFeatureNames =
  Set.fromList
    [ "ca-derivations",
      "impure-derivations",
      "flakes",
      "fetch-tree",
      "nix-command",
      "git-hashing",
      "recursive-nix",
      "fetch-closure",
      "auto-allocate-uids",
      "cgroups",
      "dynamic-derivations",
      "parse-toml-timestamps",
      "read-only-local-store",
      "local-overlay-store",
      "configurable-impure-env",
      "mounted-ssh-store",
      "verified-fetches",
      "pipe-operators",
      "external-builders",
      "blake3-hashes"
    ]

-- | @flakes@: flake references and the fetchers only flakes use.
flakesFeature :: ExperimentalFeature
flakesFeature = ExperimentalFeature "flakes"

-- | @fetch-tree@: @builtins.fetchTree@, which @flakes@ turns on too.
fetchTreeFeature :: ExperimentalFeature
fetchTreeFeature = ExperimentalFeature "fetch-tree"

-- | @nix-command@: the new command line, whose @nix log@ shows a build's
-- log.
nixCommandFeature :: ExperimentalFeature
nixCommandFeature = ExperimentalFeature "nix-command"

-- | @verified-fetches@: a Git input's commit signature attributes.
verifiedFetchesFeature :: ExperimentalFeature
verifiedFetchesFeature = ExperimentalFeature "verified-fetches"

-- | @ca-derivations@: derivation outputs addressed by their content, with
-- no hash fixed in advance.
caDerivationsFeature :: ExperimentalFeature
caDerivationsFeature = ExperimentalFeature "ca-derivations"

-- | @impure-derivations@: derivations whose outputs are not reproducible.
impureDerivationsFeature :: ExperimentalFeature
impureDerivationsFeature = ExperimentalFeature "impure-derivations"

-- | @dynamic-derivations@: outputs hashed as text, and derivations that
-- depend on the outputs of others.
dynamicDerivationsFeature :: ExperimentalFeature
dynamicDerivationsFeature = ExperimentalFeature "dynamic-derivations"

-- | @git-hashing@: the Git method of hashing an output.
gitHashingFeature :: ExperimentalFeature
gitHashingFeature = ExperimentalFeature "git-hashing"

-- | @blake3-hashes@: the BLAKE3 hash algorithm.
blake3HashesFeature :: ExperimentalFeature
blake3HashesFeature = ExperimentalFeature "blake3-hashes"

-- | The name a feature had before upstream stabilized it as a setting,
-- which the setting refuses with a warning naming the setting.
stabilizedUrlLiterals :: Text
stabilizedUrlLiterals = "no-url-literals"

-- | The features a configuration enables, and the warnings parsing its
-- values gave, in the order given, which the caller reports once the
-- configuration is read.
data FeatureSet = FeatureSet
  { fsFeatures :: !(Set ExperimentalFeature),
    fsWarnings :: ![Text]
  }
  deriving (Eq, Show)

-- | No feature, upstream's default.
noFeatures :: FeatureSet
noFeatures = FeatureSet Set.empty []

-- | Whether a feature is on.
featureEnabled :: ExperimentalFeature -> FeatureSet -> Bool
featureEnabled feature = Set.member feature . fsFeatures

-- | The warnings parsing the set's values gave.
featureSetWarnings :: FeatureSet -> [Text]
featureSetWarnings = fsWarnings

-- | Parse a value as upstream's setting parses one: its whitespace
-- separated names as a set, so a repeated name counts once and the names
-- are read in byte order, each it does not know dropped with a warning.
-- One that turns another on brings it.
parseFeatures :: ByteString -> FeatureSet
parseFeatures value = foldr add noFeatures (Set.toAscList names)
  where
    names = Set.fromList (tokens value)
    add raw (FeatureSet features warnings)
      | name `Set.member` knownFeatureNames = FeatureSet (Set.union (withImplied (ExperimentalFeature name)) features) warnings
      | name == stabilizedUrlLiterals =
          FeatureSet features (("experimental feature '" <> name <> "' has been stabilized and renamed; use 'lint-url-literals = fatal' setting instead") : warnings)
      | otherwise = FeatureSet features (("unknown experimental feature '" <> name <> "'") : warnings)
      where
        name = TE.decodeUtf8With lenientDecode raw

-- | A feature and the one it turns on, if it does.
withImplied :: ExperimentalFeature -> Set ExperimentalFeature
withImplied feature
  | feature == flakesFeature = Set.fromList [flakesFeature, fetchTreeFeature]
  | otherwise = Set.singleton feature

-- | An assignment of the setting: its features replace the set's, and
-- its warnings follow the set's.
replaceFeatures :: FeatureSet -> FeatureSet -> FeatureSet
replaceFeatures (FeatureSet _ earlier) (FeatureSet features warnings) = FeatureSet features (earlier ++ warnings)

-- | An @extra-@ assignment: its features join the set's.
addFeatures :: FeatureSet -> FeatureSet -> FeatureSet
addFeatures (FeatureSet held earlier) (FeatureSet features warnings) = FeatureSet (Set.union held features) (earlier ++ warnings)

-- | Refuse what needs a feature that is off, in upstream's words.
requireFeature :: ExperimentalFeature -> FeatureSet -> Either Text ()
requireFeature feature set
  | featureEnabled feature set = Right ()
  | otherwise = Left (missingFeatureMessage (featureName feature) Nothing)

-- | The refusal of what needs the feature of the given name while it is
-- off, in upstream's words, with the reason it was needed in parentheses
-- when one is given.  It takes the name, as 'featureName' spells it, so a caller that names a
-- feature it holds no t'ExperimentalFeature' for is refused in the same
-- words.
missingFeatureMessage :: Text -> Maybe Text -> Text
missingFeatureMessage name reason =
  "experimental Nix feature '"
    <> name
    <> "' is disabled"
    <> maybe "" (\why -> " (" <> why <> ")") reason
    <> "; add '--extra-experimental-features "
    <> name
    <> "' to enable it"

-- | What nova-nix says of a feature that is on and that it does not
-- implement: upstream would honour the setting, and nova-nix cannot.
unimplementedFeatureMessage :: ExperimentalFeature -> Text
unimplementedFeatureMessage feature =
  "experimental Nix feature '" <> featureName feature <> "' is enabled, but nova-nix does not implement it"
