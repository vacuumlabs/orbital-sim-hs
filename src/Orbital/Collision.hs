-- | Perfectly inelastic collisions: bodies that touch (centres closer than the
--   sum of their radii) merge into one body conserving mass and momentum.
--
--   Merging works on whole connected clusters, not just pairs, so a pile-up of
--   several bodies in one frame collapses to a single body at once.
--
--   This breaks the "bodies are never removed or reordered" invariant that
--   'Orbital.Physics.step' upholds, so 'resolveCollisions' returns, per
--   survivor, the indices of the bodies it absorbed — callers ('Orbital.Sim')
--   use that to realign their parallel data (trails, styles, followed body).
module Orbital.Collision
  ( resolveCollisions
  , mergeCluster
  ) where

import Data.Graph (Edge, buildG, components)
import Data.List (maximumBy, sort)
import Data.Ord (comparing)
import Data.Tree (flatten)

import Orbital.Vec2
import Orbital.Body

-- | Merge every colliding cluster into one body. Each result pairs a surviving
--   body with the ascending original indices that formed it; a body that hit
--   nothing passes through as a singleton @[i]@. Ordered by smallest index.
resolveCollisions :: [Body] -> [(Body, [Int])]
resolveCollisions bs =
  [ (merge members, members) | members <- clusters ]
  where
    -- 'components' treats edges as undirected, so one direction per touching
    -- pair is enough. It hands back each component as a DFS tree, in preorder;
    -- the sorts restore this function's contract: members ascending, clusters
    -- ordered by their smallest member.
    graph    = buildG (0, length bs - 1) (collidingPairs bs)
    clusters = sort (map (sort . flatten) (components graph))

    merge members = case map (bs !!) members of
      [b]     -> b             -- nothing merged
      cluster -> mergeCluster cluster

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
    indexed = zip [0 :: Int ..] bs

    touching a b =
      let d    = bodyPos a .-. bodyPos b
          rsum = bodyRadius a + bodyRadius b
      in (d `dot` d) < rsum * rsum

-- | Fuse a cluster into one body, conserving mass and momentum. The survivor
--   takes the heaviest member's id and name, and a volume-preserving radius
--   @r = (Σ rₖ³)^(1/3)@.
mergeCluster :: [Body] -> Body
mergeCluster cluster = Body
  { bodyId     = bodyId heaviest
  , bodyName   = bodyName heaviest
  , bodyMass   = totalMass
  , bodyRadius = (sum [ bodyRadius b ** 3 | b <- cluster ]) ** (1 / 3)
  , bodyPos    = weightedSum bodyPos
  , bodyVel    = weightedSum bodyVel
  }
  where
    totalMass   = sum (map bodyMass cluster)
    heaviest    = maximumBy (comparing bodyMass) cluster
    -- mass-weighted average of a vector field: Σ mₖ·(field bₖ) / Σ mₖ
    weightedSum field =
      foldr (\b acc -> acc .+. (field b .* bodyMass b)) zero cluster
        .* (1 / totalMass)
