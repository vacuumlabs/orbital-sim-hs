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

import Data.List (maximumBy)
import Data.Ord (comparing)
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import Data.IntSet (IntSet)
import qualified Data.IntSet as IntSet

import Orbital.Vec2
import Orbital.Body

-- | Merge every colliding cluster into one body. Each result pairs a surviving
--   body with the ascending original indices that formed it; a body that hit
--   nothing passes through as a singleton @[i]@. Ordered by smallest index.
resolveCollisions :: [Body] -> [(Body, [Int])]
resolveCollisions bs =
  [ (merge members, members) | members <- clusters ]
  where
    indexed  = zip [0 :: Int ..] bs
    clusters = components (length bs) (collidingPairs indexed)

    merge members = case map (bs !!) members of
      [b]     -> b             -- nothing merged
      cluster -> mergeCluster cluster

-- | All unordered index pairs @(i, j)@ whose bodies overlap: the distance
--   between their centres is below the sum of their physical radii.
collidingPairs :: [(Int, Body)] -> [(Int, Int)]
collidingPairs indexed =
  [ (i, j)
  | (i, a) <- indexed
  , (j, b) <- indexed
  , i < j
  , touching a b ]
  where
    touching a b =
      let d    = bodyPos a .-. bodyPos b
          rsum = bodyRadius a + bodyRadius b
      in (d `dot` d) < rsum * rsum

-- | Connected components of @n@ nodes over a list of undirected edges, each as
--   an ascending index list, the components ordered by their smallest member.
components :: Int -> [(Int, Int)] -> [[Int]]
components n edges = go 0 IntSet.empty
  where
    -- Adjacency, built once; each edge added both ways.
    adj :: IntMap [Int]
    adj = IntMap.fromListWith (++)
            (concatMap (\(a, b) -> [(a, [b]), (b, [a])]) edges)

    neighbours i = IntMap.findWithDefault [] i adj

    -- Seeds ascending, so each component's seed is its minimum (hence the
    -- ordering). @visited@ skips seeds already absorbed by an earlier component.
    go :: Int -> IntSet -> [[Int]]
    go i visited
      | i >= n                    = []
      | i `IntSet.member` visited = go (i + 1) visited
      | otherwise =
          let comp = flood [i] IntSet.empty
          in IntSet.toAscList comp : go (i + 1) (IntSet.union visited comp)

    -- Edges never cross components, so flood needs only one set: the component
    -- it builds doubles as its visited set. DFS over a stack; the pop-time
    -- guard skips already-seen nodes.
    flood :: [Int] -> IntSet -> IntSet
    flood []       comp = comp
    flood (i : fs) comp
      | i `IntSet.member` comp = flood fs comp
      | otherwise              = flood (neighbours i ++ fs) (IntSet.insert i comp)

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
