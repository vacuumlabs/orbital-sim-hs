-- | A bounded history of a body's past positions, used to draw orbit trails.
module Orbital.Trail
  ( Trail(..)
  , emptyTrail
  , push
  ) where

import Orbital.Vec2 (Vec2)

-- | Past positions, newest first. Never holds more than 'trailMax' points.
data Trail = Trail
  { trailMax    :: !Int
  , trailPoints :: ![Vec2]
  } deriving (Eq, Show)

-- | An empty trail that will retain at most @n@ points.
emptyTrail :: Int -> Trail
emptyTrail n = Trail n []

-- | Record a new position: prepend it (newest first), then drop anything
--   beyond the cap. 'take' keeps memory bounded no matter how long the sim
--   runs.
push :: Vec2 -> Trail -> Trail
push p (Trail n ps) = Trail n (take n (p : ps))
