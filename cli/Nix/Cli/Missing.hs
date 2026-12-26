-- | What @build --dry-run@ prints: the derivations a build would build,
-- the paths it would download and the paths it has no way to make, in the
-- lines @nix-build --dry-run@ prints.
module Nix.Cli.Missing
  ( missingLines,
  )
where

import Data.Bifunctor (first)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Nix.Realise (MissingPaths (..))
import Nix.ReferenceOrder (ReferenceCycle (..), orderByReferences)
import Nix.Store.DB (referenceCycleMessage)
import Nix.Store.Path (StorePath (spName), defaultStoreDir, storePathToText)
import Nix.Store.Size (renderSize)

-- | The lines for what realising would take, given what each derivation to
-- build references, or what is said of a cycle among those.  A derivation
-- comes after each of the others it references, a path to download by its
-- name, and a list that is empty has no line.  Paths are spelled under the
-- logical store directory, as the line a build starts with spells its
-- derivation.
missingLines :: Map StorePath (Set StorePath) -> MissingPaths -> Either Text [Text]
missingLines references missing = first cycleText (described . map fst <$> orderByReferences referencesOf (Map.fromSet id (mpBuild missing)))
  where
    referencesOf path = Map.findWithDefault Set.empty path references
    cycleText (ReferenceCycle path referrer) = referenceCycleMessage (spelled path) (spelled referrer)
    spelled = storePathToText defaultStoreDir
    described ordered =
      concat
        [ listed building ordered,
          listed fetching (sortOn spName (Set.toAscList (mpSubstitute missing))),
          listed (const "don't know how to build these paths:") (Set.toAscList (mpUnknown missing))
        ]
    listed :: (Int -> Text) -> [StorePath] -> [Text]
    listed heading paths
      | null paths = []
      | otherwise = heading (length paths) : map (("  " <>) . spelled) paths
    building :: Int -> Text
    building 1 = "this derivation will be built:"
    building count = "these " <> T.pack (show count) <> " derivations will be built:"
    fetching :: Int -> Text
    fetching 1 = "this path will be fetched " <> sizes
    fetching count = "these " <> T.pack (show count) <> " paths will be fetched " <> sizes
    sizes = "(" <> renderSize (toInteger (mpDownloadSize missing)) <> " download, " <> renderSize (toInteger (mpNarSize missing)) <> " unpacked):"
