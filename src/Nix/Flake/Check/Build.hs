-- | Building what a check of a flake leaves to be built
-- ('Nix.Flake.Check.checkedBuilds'): one derivation after another, each
-- once those it needs are built, and what is said of the ones that fail.
module Nix.Flake.Check.Build
  ( -- * Building
    AfterFailure (..),
    Builder (..),
    buildEach,

    -- * What failed
    failedBuilds,
  )
where

import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Nix.Store.Path (StorePath (spName), defaultStoreDir, storePathToText)

-- | What becomes of the derivations left once one has failed.
data AfterFailure
  = StopBuilding
  | -- | Under @--keep-going@.
    BuildTheRest
  deriving (Eq, Show)

-- | How a derivation is built, and what is said when one is not.
data Builder m failure = Builder
  { -- | Build one whose inputs are there.
    buildOne :: !(StorePath -> m (Either failure ())),
    -- | The failure of one that is not built because this many of the
    -- derivations it needs failed.
    inputsFailed :: !(StorePath -> Int -> m failure),
    -- | Say at once that one failed, where others need it.
    sayFailed :: !(failure -> m ())
  }

-- | Build derivations, given for each those of the others that it needs, and
-- give the failures of those that were asked for.  Each derivation that is not
-- asked for must be needed, directly or through others, by one that is.  Of
-- those that can be built at one time the first by name is.
buildEach :: (Monad m) => AfterFailure -> Builder m failure -> Set StorePath -> Map StorePath (Set StorePath) -> m (Map StorePath failure)
buildEach after builder asked needs = Map.restrictKeys <$> go Map.empty (Map.map Set.size needs) (byName (Map.keysSet (Map.filter Set.null needs))) <*> pure asked
  where
    byName = Set.map (\drvPath -> (spName drvPath, drvPath))
    neededFor = Map.fromListWith Set.union [(need, Set.singleton drvPath) | (drvPath, those) <- Map.toList needs, need <- toList those]
    dependents drvPath = Map.findWithDefault Set.empty drvPath neededFor
    go failed waitingFor ready = case Set.minView ready of
      Nothing -> pure failed
      Just ((_, drvPath), others) ->
        attempt drvPath (Set.size (Map.findWithDefault Set.empty drvPath needs `Set.intersection` Map.keysSet failed)) >>= \outcome -> case (outcome, after) of
          (Right (), _) -> onward failed
          (Left failure, StopBuilding) -> upward failed drvPath failure
          (Left failure, BuildTheRest) -> said drvPath failure *> onward (Map.insert drvPath failure failed)
        where
          fewer = Map.map (subtract 1) (Map.restrictKeys waitingFor (dependents drvPath))
          onward found = go found (Map.union fewer waitingFor) (others <> byName (Map.keysSet (Map.filter (== 0) fewer)))
    attempt drvPath lost
      | lost > 0 = Left <$> inputsFailed builder drvPath lost
      | otherwise = buildOne builder drvPath
    said drvPath failure
      | Set.null (dependents drvPath) = pure ()
      | otherwise = sayFailed builder failure
    -- Building stops, but for what was asked for and needs the one that
    -- failed, which fails with it.
    upward failed drvPath failure = case Set.minView (byName (dependents drvPath)) of
      Just ((_, dependent), _)
        | drvPath `Set.notMember` asked -> said drvPath failure *> inputsFailed builder dependent 1 >>= upward failed dependent
      _ -> pure (Map.insert drvPath failure failed)

-- | What is said of the derivations that failed, in the order of their
-- paths: once for each check one is, given the attribute paths of the
-- checks, and once for one that is none, which a check needs.
failedBuilds :: Map StorePath (NonEmpty Text) -> Map StorePath ByteString -> [ByteString]
failedBuilds checks = concatMap (uncurry said) . Map.toAscList
  where
    said drvPath why = case toList <$> Map.lookup drvPath checks of
      Just paths -> ["failed to build attribute '" <> TE.encodeUtf8 path <> "', " <> failure | path <- paths]
      Nothing -> [failure]
      where
        failure = "build of '" <> TE.encodeUtf8 (storePathToText defaultStoreDir drvPath) <> "^*' failed: " <> why
