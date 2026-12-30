-- | Upgrading a profile's packages: which of them can be and from which
-- flakes, which of those their flakes have changed since, and the manifest
-- once they are upgraded.
--
-- A package can be upgraded when a flake made it and the reference it was
-- added by names no one tree: the flake is then fetched again by that
-- reference, and evaluated at the attribute and for the outputs the manifest
-- records.  The flake is the unit of that.  Its packages are looked at
-- together, so it is fetched, read and called once.
module Nix.Profile.Upgrade
  ( -- * What can be upgraded
    Recorded (..),
    FlakePackages (..),
    flakePackages,

    -- * What a flake has now
    changedPackages,
    Latest (..),
    latestPaths,
    Upgrade (..),
    upgradeLine,

    -- * Upgrading
    upgradedElement,
    upgradeManifest,

    -- * Telling a program
    upgradeReport,
  )
where

import Control.Monad (when)
import Control.Monad.Except (withExceptT)
import Control.Monad.Writer.Strict (tell)
import Data.Foldable (asum)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Ord (Down (..))
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Nix.Daemon.Protocol (OutputName (..), outputsSpecNames)
import Nix.Fetch.Input (InputContext, TreeRequirement (..), inputLocked)
import Nix.Fetch.Url (Checked, bytesToTextLossy)
import Nix.Flake.Ref (FlakeRef (..), flakeRefToString, parseFlakeRef)
import Nix.Json (Json (..))
import Nix.Profile.Manifest (Element (..), FlakeSource (..), Manifest (..), drvNameVersion, elementIdentifier)
import Nix.Store.Path (StorePath (spName))

-- ---------------------------------------------------------------------------
-- What can be upgraded
-- ---------------------------------------------------------------------------

-- | A package as a profile has it.
data Recorded = Recorded
  { recordedElement :: !Element,
    -- | Where it is from.  The reference of the tree it was made from is
    -- spelled as a manifest writes it now, which an older release may have
    -- done in another way.
    recordedSource :: !FlakeSource
  }
  deriving (Eq, Show)

-- | The packages of a profile that were added by one reference of a flake.
data FlakePackages = FlakePackages
  { flakeReference :: !FlakeRef,
    -- | The packages, by their names in the profile, of which there is one at
    -- least.
    packagesFrom :: !(Map Text Recorded)
  }
  deriving (Eq, Show)

-- | The packages of a profile that can be upgraded, by the flakes they are
-- from, in the order of the first name each has, and a warning for each that
-- cannot be.
flakePackages :: InputContext -> Map Text Element -> Checked [FlakePackages]
flakePackages ctx elements = do
  candidates <- catMaybes <$> traverse (uncurry (candidate ctx)) (Map.toAscList elements)
  when (null candidates && not (Map.null elements)) $
    tell ["Found some packages but none of them could be upgraded."]
  pure (sortOn (Map.keys . packagesFrom) (Map.elems (Map.fromListWith together candidates)))
  where
    together one other = one {packagesFrom = packagesFrom one <> packagesFrom other}

-- | The package of a name, under its flake's reference as messages write it,
-- or nothing for one that cannot be upgraded, which is warned of.
candidate :: InputContext -> Text -> Element -> Checked (Maybe (Text, FlakePackages))
candidate ctx name element = case elementSource element of
  Nothing -> passOver "it was not added from a flake, so it can't be checked for upgrades!"
  Just source -> do
    given <- recordedReference (sourceOriginalUrl source)
    made <- recordedReference (sourceUrl source) >>= shownReference ctx
    locked <- isLocked ctx given
    if locked
      then passOver "it was added from a locked flake reference so it can't be upgraded!"
      else do
        shown <- shownReference ctx given
        pure (Just (shown, FlakePackages given (Map.singleton name (Recorded element source {sourceUrl = made}))))
  where
    passOver :: Text -> Checked (Maybe a)
    passOver why = Nothing <$ tell ["Found package '" <> elementIdentifier element <> "', but " <> why]
    recordedReference :: Text -> Checked FlakeRef
    recordedReference url =
      withExceptT
        (("the flake reference '" <> url <> "' of the package '" <> name <> "' cannot be read: ") <>)
        (parseFlakeRef ctx RequireTree (TE.encodeUtf8 url))

isLocked :: InputContext -> FlakeRef -> Checked Bool
isLocked ctx = inputLocked ctx . flakeInput

shownReference :: InputContext -> FlakeRef -> Checked Text
shownReference ctx = fmap bytesToTextLossy . flakeRefToString ctx

-- ---------------------------------------------------------------------------
-- What a flake has now
-- ---------------------------------------------------------------------------

-- | The packages there may be an upgrade of, given the reference their flake
-- is fetched as: all but those that were made from that very tree, of which
-- there is nothing to evaluate.  A reference that names no one tree, as that
-- of a work tree with changes, is the same whatever the tree holds, so each
-- package is looked at.
--
-- Nothing else a package may depend on is looked at, such as the environment
-- under @--impure@, an input that a flag gives, or another lock file: upstream
-- leaves a package whose flake is the same tree as well.
changedPackages :: InputContext -> FlakeRef -> Map Text Recorded -> Checked (Map Text Recorded)
changedPackages ctx fetched packages = do
  oneTree <- isLocked ctx fetched
  shown <- shownReference ctx fetched
  pure (if oneTree then Map.filter ((/= shown) . sourceUrl . recordedSource) packages else packages)

-- | A package as its flake has it now.
data Latest = Latest
  { ltDerivation :: !StorePath,
    -- | The outputs that are wanted of it, by name.
    ltOutputs :: !(Map Text StorePath),
    -- | The names of every output it has.
    ltOutputNames :: !(Set Text)
  }
  deriving (Eq, Show)

-- | The store paths that are wanted of a package.
latestPaths :: Latest -> Set StorePath
latestPaths = Set.fromList . Map.elems . ltOutputs

-- | The upgrade of a package.
data Upgrade = Upgrade
  { upgradeOf :: !Recorded,
    -- | The reference its flake was fetched as, as a manifest writes it.
    upgradeUrl :: !Text,
    -- | The package it becomes, once that is built.
    upgradeLatest :: !Latest
  }
  deriving (Eq, Show)

-- | What the user is told of an upgrade.
upgradeLine :: Upgrade -> Text
upgradeLine (Upgrade (Recorded _ source) url _) = "upgrading '" <> sourceAttrPath source <> "' from flake '" <> sourceUrl source <> "' to '" <> url <> "'"

-- ---------------------------------------------------------------------------
-- Upgrading
-- ---------------------------------------------------------------------------

-- | The element upgraded: its store paths and its locked reference are new,
-- and its priority and whether it is active stay.
upgradedElement :: Upgrade -> Element
upgradedElement (Upgrade recorded url latest) =
  (recordedElement recorded)
    { elementPaths = latestPaths latest,
      elementSource = Just (recordedSource recorded) {sourceUrl = url}
    }

-- | A manifest with the elements upgraded, each under the name it has, and the
-- names of those that are left: an element that is no longer what it was when
-- the upgrade was worked out, as the profile was changed since, and not to
-- what it would become.
upgradeManifest :: Map Text Upgrade -> Manifest -> (Manifest, [Text])
upgradeManifest upgrades (Manifest elements) = (Manifest (Map.union upgraded elements), Map.keys left)
  where
    (left, upgraded) = Map.mapEitherWithKey outcome upgrades
    outcome name upgrade
      | Map.lookup name elements `elem` map Just [recordedElement (upgradeOf upgrade), becomes] = Right becomes
      | otherwise = Left ()
      where
        becomes = upgradedElement upgrade

-- ---------------------------------------------------------------------------
-- Telling a program
-- ---------------------------------------------------------------------------

-- | The packages that an upgrade would change, for a program to read: an
-- object of them by their names in the profile, each with the versions it has
-- and would have.  A flake may have changed and its package not, and there is
-- nothing new to tell of that one.
upgradeReport :: Map Text Upgrade -> Json
upgradeReport = JsonObject . Map.mapMaybe reported
  where
    reported (Upgrade (Recorded element source) url latest)
      | latestPaths latest == elementPaths element = Nothing
      | otherwise =
          Just . JsonObject . Map.map JsonString $
            Map.fromList
              [ ("attrPath", sourceAttrPath source),
                ("originalUrl", sourceOriginalUrl source),
                ("url", sourceUrl source),
                ("newUrl", url),
                ("version", versionIn (askedOutputs source <> ltOutputNames latest) (elementPaths element)),
                ("newVersion", versionIn (ltOutputNames latest) (latestPaths latest))
              ]
    askedOutputs source = Set.map (\(OutputName name) -> name) (fromMaybe Set.empty (sourceOutputs source >>= outputsSpecNames))

-- | The version that the store paths of a package have, from their names,
-- given names its outputs may have.  The name of an output other than @out@
-- ends in the output's own, which is no part of the version, and one that is
-- not among those given shows as what the names do not share.
versionIn :: Set Text -> Set StorePath -> Text
versionIn outputs = drvNameVersion . T.intercalate "-" . shared . map (T.splitOn "-" . ofPackage . spName) . Set.toAscList
  where
    ofPackage name = fromMaybe name (asum [T.stripSuffix ("-" <> output) name | output <- longestFirst, output /= "out"])
    longestFirst = sortOn (Down . T.length) (Set.toList outputs)
    -- The parts that every name starts with.
    shared [] = []
    shared (first : others) = foldl' (\start name -> map fst (takeWhile (uncurry (==)) (zip start name))) first others
