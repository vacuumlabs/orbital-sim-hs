-- | The domain model: a celestial 'Body' and the 'World' of all bodies.
--   Both are immutable; a simulation step produces a brand-new 'World'.
module Orbital.Body
  ( BodyId(..)
  , Body(..)
  , World(..)
  , totalMomentum
  , defaultDensity
  , radiusFromMass
  ) where

import Orbital.Vec2

-- | A body's stable identity.
newtype BodyId = BodyId Int
  deriving (Eq, Ord, Show)

-- | A single celestial body. Position and velocity are in SI units
--   (metres, metres/second); mass in kilograms.
--
--   'bodyId' is a stable identity, assigned once by 'Orbital.Sim.initSim' and
--   never reused or reordered afterwards, so trails, styles, and the followed
--   body are all keyed by it. Scenario decoding leaves it at a placeholder;
--   'Orbital.Sim.initSim' is the only place ids are minted.
--
--   'bodyRadius' is the *physical* radius in metres, used solely for collision
--   detection (two bodies merge when their centres are within the sum of their
--   radii). 'Orbital.Style.styleRadius' is a different quantity altogether: a
--   fixed size in screen pixels. bodyRadius is a world measurement, styleRadius
--   a screen one, and zoom is what decouples them — zooming changes how many
--   metres a pixel covers, never the drawn size of a disc.
data Body = Body
  { bodyId     :: !BodyId
  , bodyName   :: String
  , bodyMass   :: !Double
  , bodyRadius :: !Double
  , bodyPos    :: !Vec2
  , bodyVel    :: !Vec2
  } deriving (Eq, Show)

-- | The whole simulation state: just the list of bodies.
newtype World = World { bodies :: [Body] }
  deriving (Eq, Show)

-- | Total linear momentum, Σ mᵢ·vᵢ. Conserved by the integrator *and* by a
--   perfectly inelastic merge, so it makes an excellent test invariant for both
--   'Orbital.Physics.step' and 'Orbital.Collision.resolveCollisions' (see
--   test/Spec.hs).
totalMomentum :: World -> Vec2
totalMomentum (World bs) =
  foldr (\b acc -> acc .+. (bodyVel b .* bodyMass b)) zero bs

-- | A stand-in density (kg/m³, roughly that of the Sun) used to derive a
--   plausible physical radius when a scenario omits one. Treating a body as a
--   uniform sphere, mass = ρ·(4/3)·π·r³, so r = (3·m / (4·π·ρ))^(1/3).
defaultDensity :: Double
defaultDensity = 1400

-- | The radius (metres) of a uniform sphere of the given mass at
--   'defaultDensity'. Used as the fallback 'bodyRadius' for scenarios that do
--   not specify one.
radiusFromMass :: Double -> Double
radiusFromMass m = (3 * m / (4 * pi * defaultDensity)) ** (1 / 3)
