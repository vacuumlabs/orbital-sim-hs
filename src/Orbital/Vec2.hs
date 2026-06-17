-- | A minimal 2D vector type and the arithmetic the simulator needs.
--   Everything here is pure and total.
module Orbital.Vec2
  ( Vec2(..)
  , (.+.), (.-.), (.*)
  , dot, magnitude, zero
  ) where

-- | A 2D vector. Strict fields keep the simulation from building up
--   thunks over many steps.
data Vec2 = Vec2 { vx :: !Double, vy :: !Double }
  deriving (Eq, Show)

infixl 6 .+., .-.   -- same precedence as (+)/(-)
infixl 7 .*         -- same precedence as (*)

-- | Vector addition.
(.+.) :: Vec2 -> Vec2 -> Vec2
Vec2 ax ay .+. Vec2 bx by = Vec2 (ax + bx) (ay + by)

-- | Vector subtraction.
(.-.) :: Vec2 -> Vec2 -> Vec2
Vec2 ax ay .-. Vec2 bx by = Vec2 (ax - bx) (ay - by)

-- | Scale a vector by a scalar.
(.*) :: Vec2 -> Double -> Vec2
Vec2 ax ay .* s = Vec2 (ax * s) (ay * s)

-- | Dot product.
dot :: Vec2 -> Vec2 -> Double
dot (Vec2 ax ay) (Vec2 bx by) = ax * bx + ay * by

-- | Euclidean length.
magnitude :: Vec2 -> Double
magnitude v = sqrt (v `dot` v)

-- | The zero vector (additive identity).
zero :: Vec2
zero = Vec2 0 0
