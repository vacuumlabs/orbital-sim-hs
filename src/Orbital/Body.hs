-- | The domain model: a celestial 'Body' and the 'World' of all bodies.
--   Both are immutable; a simulation step produces a brand-new 'World'.
module Orbital.Body
  ( Body(..)
  , World(..)
  , totalMomentum
  ) where

import Orbital.Vec2

-- | A single celestial body. Position and velocity are in SI units
--   (metres, metres/second); mass in kilograms.
data Body = Body
  { bodyName :: String
  , bodyMass :: !Double
  , bodyPos  :: !Vec2
  , bodyVel  :: !Vec2
  } deriving (Eq, Show)

-- | The whole simulation state: just the list of bodies.
newtype World = World { bodies :: [Body] }
  deriving (Eq, Show)

-- | Total linear momentum, Σ mᵢ·vᵢ. Conserved by the integrator, so it
--   makes an excellent test invariant (see test/Spec.hs).
totalMomentum :: World -> Vec2
totalMomentum (World bs) =
  foldr (\b acc -> acc .+. (bodyVel b .* bodyMass b)) zero bs
