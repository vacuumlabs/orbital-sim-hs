-- | Perfectly inelastic collisions: bodies that touch (centres closer than the
--   sum of their radii) merge into one body conserving mass and momentum.
--
--   Merging works on whole connected clusters, not just pairs, so a pile-up of
--   several bodies in one frame collapses to a single body at once.
--
--   This is a purposeful simplification. A real impact is not a merge: how it
--   ends depends on the collision speed, the angle, and how rigid the bodies
--   are. They can bounce apart, or shatter, or throw off debris that settles
--   into new bodies of its own — so N bodies going in can leave any number
--   coming out, not always one. Here N always becomes 1.
--
--   'resolveCollisions' reports each survivor with the bodies it was made from.
module Orbital.Collision
  ( Cluster(..)
  , clusterBody
  , clusterMembers
  , resolveCollisions
  , mergeCluster
  ) where

import qualified Data.IntMap.Strict as IntMap
import qualified Data.List.NonEmpty as NE

import Data.Foldable (maximumBy)
import Data.Graph (Edge, buildG, components)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty(..))
import Data.Ord (comparing)
import Data.Tree (Tree(..), flatten)

import Orbital.Vec2
import Orbital.Body

-- | What one connected group of bodies became.
data Cluster
  = Untouched Body
    -- ^ a body that collided with nothing
  | Fused Body (NonEmpty Body)
    -- ^ a merged body and the bodies it replaces. 'resolveCollisions' only
    --   builds this for two or more; the type guarantees at least one.
  deriving (Eq, Show)

-- | The body a cluster leaves in the world.
clusterBody :: Cluster -> Body
clusterBody (Untouched b) = b
clusterBody (Fused b _)   = b

-- | The bodies a cluster was formed from.
clusterMembers :: Cluster -> NonEmpty Body
clusterMembers (Untouched b) = b :| []
clusterMembers (Fused _ ms)  = ms

-- | Merge every colliding cluster into one body. Clusters are ordered by their
--   earliest member, members by their original position.
resolveCollisions :: [Body] -> [Cluster]
resolveCollisions bs = map toCluster clusteredIxs
  where
    -- 'components' treats edges as undirected, so one direction per touching
    -- pair is enough. It hands the components back in whatever order its DFS
    -- reached them, so the sorts restore this function's contract: members
    -- ascending, clusters ordered by their smallest member.
    byIndex  = IntMap.fromList (zip [0 ..] bs)
    graph    = buildG (0, length bs - 1) (collidingPairs bs)
    clusteredIxs = sort (map (NE.sort . flattenTree) (components graph))

    -- every vertex came from 'buildG' over this very list, so the lookup hits
    toCluster members = case NE.map (byIndex IntMap.!) members of
      b :| [] -> Untouched b       -- nothing merged
      ms      -> Fused (mergeCluster ms) ms

-- | 'flatten', but keeping the guarantee that a tree — and hence a graph
--   component — always holds at least its root.
flattenTree :: Tree a -> NonEmpty a
flattenTree (Node r ts) = r :| concatMap flatten ts

-- | All unordered index pairs @(i, j)@ whose bodies overlap: the distance
--   between their centres is below the sum of their physical radii.
collidingPairs :: [Body] -> [Edge]
collidingPairs bs =
  [ (i, j)
  | (i, a) <- indexed
  , (j, b) <- indexed
  , i < j
  , touching a b ]
  where
    indexed = zip [0 ..] bs

    touching a b =
      let d    = bodyPos a .-. bodyPos b
          rsum = bodyRadius a + bodyRadius b
      in (d `dot` d) < rsum * rsum

-- | Fuse a cluster into one body, conserving mass and momentum. The survivor
--   takes the heaviest member's id and name, and a volume-preserving radius
--   @r = (Σ rₖ³)^(1/3)@.
mergeCluster :: NonEmpty Body -> Body
mergeCluster cluster = Body
  { bodyId     = bodyId heaviest
  , bodyName   = bodyName heaviest
  , bodyMass   = totalMass
  , bodyRadius = sum ((** 3) . bodyRadius <$> cluster) ** (1 / 3)
  , bodyPos    = weightedSum bodyPos
  , bodyVel    = weightedSum bodyVel
  }
  where
    totalMass   = sum (bodyMass <$> cluster)
    heaviest    = maximumBy (comparing bodyMass) cluster
    -- mass-weighted average of a vector field: Σ mₖ·(field bₖ) / Σ mₖ
    weightedSum field =
      foldr (\b acc -> acc .+. (field b .* bodyMass b)) zero cluster
        .* (1 / totalMass)
