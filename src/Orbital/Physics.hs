-- | The physics core: Newtonian gravity and a Velocity Verlet integrator.
--   Everything here is a pure function of the current 'World'.
module Orbital.Physics
  ( accelerations
  , step
  ) where

import Orbital.Vec2
import Orbital.Body

-- | Acceleration on every body, in the same order as the input list.
--
--   For body i, we sum the gravitational pull of every *other* body j:
--
--       a_i = Σ_{j≠i}  G · m_j · (x_j - x_i) / (|x_j - x_i|² + ε²)^{3/2}
--
--   Newton's law gives force magnitude G·m_i·m_j / r²; dividing by m_i to
--   get acceleration cancels the body's own mass. The (…)^{3/2} denominator
--   bundles the 1/r² magnitude with the 1/r that normalises the direction
--   vector (x_j - x_i).
--
--   The softening length @eps@ is added to r² (the @ε²@ above). With eps = 0
--   this is exact Newtonian gravity; a positive eps caps the force at very
--   short range so a rare close encounter cannot blow the simulation up.
--   It is a parameter (not a constant) because the right value depends on
--   the scenario's length scale.
--
--   We index the bodies so we can skip a body's pull on itself without
--   relying on names or value-equality (two bodies could be identical).
accelerations :: Double -> Double -> [Body] -> [Vec2]
accelerations eps g bs = map accelOf indexed
  where
    indexed = zip [0 :: Int ..] bs

    accelOf (i, target) =
      foldr addPull zero [ o | (j, o) <- indexed, j /= i ]
      where
        addPull other acc =
          let d   = bodyPos other .-. bodyPos target  -- points target -> other
              r2  = (d `dot` d) + eps * eps
              -- G·m / r³  (the extra 1/r normalises d below)
              k   = g * bodyMass other / (r2 * sqrt r2)
          in acc .+. (d .* k)

-- | One step of Velocity Verlet over time @dt@ with gravitational constant
--   @g@ and softening length @eps@. Given accelerations a(t):
--
--     1. x(t+dt) = x(t) + v(t)·dt + ½·a(t)·dt²
--     2. recompute a(t+dt) from the NEW positions
--     3. v(t+dt) = v(t) + ½·(a(t) + a(t+dt))·dt
--
--   Averaging the old and new acceleration in step 3 is what makes Verlet
--   conserve energy far better than plain Euler: orbits stay closed instead
--   of slowly spiralling outwards.
--
--   Because acceleration depends on *all* positions, we must advance every
--   position first (step 1), then recompute accelerations (step 2), then
--   advance every velocity (step 3). It cannot be done one body at a time —
--   immutable data makes this ordering explicit and hard to get wrong.
step :: Double -> Double -> Double -> World -> World
step eps g dt (World bs) = World advanced
  where
    aOld = accelerations eps g bs

    -- Step 1: advance positions using the old accelerations.
    moved = zipWith advancePos bs aOld
    advancePos b a =
      b { bodyPos = bodyPos b
                    .+. (bodyVel b .* dt)
                    .+. (a .* (0.5 * dt * dt)) }

    -- Step 2: accelerations at the new positions.
    aNew = accelerations eps g moved

    -- Step 3: advance velocities using the average of old and new accels.
    advanced = zipWith3 advanceVel moved aOld aNew
    advanceVel b a0 a1 =
      b { bodyVel = bodyVel b .+. ((a0 .+. a1) .* (0.5 * dt)) }
