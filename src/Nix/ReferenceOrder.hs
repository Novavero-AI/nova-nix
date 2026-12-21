-- | The order of nodes that reference one another, as upstream orders
-- store paths and a build's outputs: a depth-first walk that lists each
-- node after every node it references, or that names the reference that
-- closes a cycle among them.  A build orders its outputs with it, a delete
-- of named paths orders a path with the paths that reference it, and a
-- registration of several paths refuses a cycle among them.
module Nix.ReferenceOrder
  ( ReferenceCycle (..),
    orderByReferences,
  )
where

import Control.Monad (foldM)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set

-- | A reference cycle, named by the reference that closes it: the node
-- reached again while it is still on the walk's path, and the node whose
-- reference reached it.
data ReferenceCycle k = ReferenceCycle
  { cycleNode :: !k,
    cycleReferrer :: !k
  }
  deriving (Eq, Show)

-- | Where the walk in 'orderByReferences' is: the nodes it has entered,
-- and the ones it has finished, the last finished first.
data Walk k v = Walk
  { walkEntered :: !(Set k),
    walkFinished :: ![(k, v)]
  }

-- | Order nodes so that each follows every node it references, or report
-- a cycle among them, as upstream's topological sort does; upstream lists
-- the nodes in the reverse of this order, each before every node it
-- references.
--
-- The walk is upstream's depth-first one, so the order and the cycle it
-- reports are upstream's too: it starts from each node in ascending
-- order, follows each node's references in ascending order, ignores a
-- self-reference and a reference to a node not in the map, and lists a
-- node once everything it references is listed.  The first reference that
-- leads back to a node still on the path is the cycle reported.
orderByReferences :: (Ord k) => (v -> Set k) -> Map k v -> Either (ReferenceCycle k) [(k, v)]
orderByReferences references nodes =
  reverse . walkFinished <$> foldM (visit Set.empty) (Walk Set.empty []) (Map.toAscList nodes)
  where
    visit onPath walk node@(key, value)
      | Set.member key (walkEntered walk) = Right walk
      | otherwise = do
          let referenced =
                [ (child, childValue)
                | child <- Set.toAscList (references value),
                  child /= key,
                  Just childValue <- [Map.lookup child nodes]
                ]
          finished <-
            foldM
              (follow (Set.insert key onPath) key)
              walk {walkEntered = Set.insert key (walkEntered walk)}
              referenced
          pure finished {walkFinished = node : walkFinished finished}
    follow onPath referrer walk child@(key, _)
      | Set.member key onPath = Left (ReferenceCycle key referrer)
      | otherwise = visit onPath walk child
