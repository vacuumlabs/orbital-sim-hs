-- | The animated simulation state: the physics 'World' plus everything the
--   player needs on top of it (orbit trails, per-body styles, view scale,
--   pause flag). This — not 'World' — is what gloss animates.
module Orbital.Sim
  ( SimState(..)
  , trailLength
  , initSim
  , advanceSim
  , togglePause
  ) where

import Orbital.Body
import Orbital.Physics (step)
import Orbital.Style (Style)
import Orbital.Trail
import Orbital.Scenario

-- | Number of past positions retained per body (~5 s at 60 fps).
trailLength :: Int
trailLength = 300

-- | INVARIANT: 'simTrails' and 'simStyles' are index-aligned with
--   @bodies simWorld@. This holds because 'Physics.step' never adds,
--   removes, or reorders bodies — it maps over them with 'zipWith', so the
--   list keeps the same length and order forever.
data SimState = SimState
  { simWorld     :: !World
  , simTrails    :: ![Trail]    -- index-aligned with bodies simWorld
  , simStyles    :: ![Style]    -- index-aligned; static
  , simG         :: !Double
  , simDt        :: !Double
  , simViewScale :: !Double     -- metres per pixel
  , simSoftening :: !Double     -- softening length passed to Physics.step
  , simPaused    :: !Bool       -- when True, advanceSim is a no-op
  } deriving (Eq, Show)

-- | Build the initial simulation state from a parsed scenario. Each body's
--   trail is seeded with its starting position so a point shows at once.
--   Starts unpaused.
initSim :: Scenario -> SimState
initSim sc = SimState
  { simWorld     = World bs
  , simTrails    = [ push (bodyPos b) (emptyTrail trailLength) | b <- bs ]
  , simStyles    = map specStyle specs
  , simG         = scenarioG sc
  , simDt        = scenarioDt sc
  , simViewScale = scenarioViewScale sc
  , simSoftening = scenarioSoftening sc
  , simPaused    = False
  }
  where
    specs = scenarioSpecs sc
    bs    = map specBody specs

-- | Advance the simulation by @n@ physics steps, then record one trail
--   point per body. A no-op while paused, so physics and trails freeze.
advanceSim :: Int -> SimState -> SimState
advanceSim n s
  | simPaused s = s
  | otherwise   =
      let world'  = iterate (step (simSoftening s) (simG s) (simDt s))
                            (simWorld s) !! n
          trails' = zipWith push (map bodyPos (bodies world')) (simTrails s)
      in s { simWorld = world', simTrails = trails' }

-- | Flip the paused flag.
togglePause :: SimState -> SimState
togglePause s = s { simPaused = not (simPaused s) }
