-- | The animated simulation state: the physics 'World' plus everything the
--   player needs on top of it (orbit trails, per-body styles, view scale,
--   pause flag). This — not 'World' — is what gloss animates.
module Orbital.Sim
  ( SimState(..)
  , trailLength
  , defaultStepsPerFrame
  , initSim
  , advanceSim
  , togglePause
  , zoomBy
  , resetZoom
  , panBy
  , resetPan
  , speedUpBy
  , resetSpeed
  , toggleTrails
  , cycleFollowedBody
  , resetFollowedBody
  ) where

import Orbital.Vec2
import Orbital.Body
import Orbital.Physics (step)
import Orbital.Style (Style)
import Orbital.Trail
import Orbital.Scenario

-- | Number of past positions retained per body (~5 s at 60 fps).
trailLength :: Int
trailLength = 300

-- | Physics steps advanced per rendered frame (each uses the scenario's
--   fixed dt; more steps = faster motion without hurting stability).
defaultStepsPerFrame :: Int
defaultStepsPerFrame = 24

-- | INVARIANT: 'simTrails' and 'simStyles' are index-aligned with
--   @bodies simWorld@. This holds because 'Physics.step' never adds,
--   removes, or reorders bodies — it maps over them with 'zipWith', so the
--   list keeps the same length and order forever.
data SimState = SimState
  { simWorld      :: !World
  , simTrails     :: ![Trail]    -- index-aligned with bodies simWorld
  , simStyles     :: ![Style]    -- index-aligned; static
  , simG          :: !Double
  , simDt         :: !Double
  , simViewScale  :: !Double     -- metres per pixel (live; changed by zoom)
  , simBaseScale  :: !Double     -- the scenario's original metresPerPixel (for reset)
  , simSoftening  :: !Double     -- softening length passed to Physics.step
  , simPaused     :: !Bool       -- when True, advanceSim is a no-op
  , simViewCentre :: !Vec2       -- centre of the viewport
  , stepsPerFrame :: !Int        -- physics stepsPerFrame 
  , drawTrails    :: !Bool
  , simFollow     :: Maybe Int   -- index of followed body
  } deriving (Eq, Show)

-- | Build the initial simulation state from a parsed scenario. Each body's
--   trail is seeded with its starting position so a point shows at once.
--   Starts unpaused.
initSim :: Scenario -> SimState
initSim sc = SimState
  { simWorld      = World bs
  , simTrails     = [ push (bodyPos b) (emptyTrail trailLength) | b <- bs ]
  , simStyles     = map specStyle specs
  , simG          = scenarioG sc
  , simDt         = scenarioDt sc
  , simViewScale  = scenarioViewScale sc
  , simBaseScale  = scenarioViewScale sc
  , simSoftening  = scenarioSoftening sc
  , simPaused     = False
  , simViewCentre = zero
  , stepsPerFrame = defaultStepsPerFrame
  , drawTrails    = True
  , simFollow     = Nothing
  }
  where
    specs = scenarioSpecs sc
    bs    = map specBody specs

-- | Advance the simulation by @n@ physics steps, then record one trail
--   point per body. A no-op while paused, so physics and trails freeze.
advanceSim :: SimState -> SimState
advanceSim s
  | simPaused s = s
  | otherwise   =
      let world'  = iterate (step (simSoftening s) (simG s) (simDt s))
                            (simWorld s) !! stepsPerFrame s
          trails' = zipWith push (map bodyPos (bodies world')) (simTrails s)
      in s { simWorld = world', simTrails = trails' }

-- | Flip the paused flag.
togglePause :: SimState -> SimState
togglePause s = s { simPaused = not (simPaused s) }

-- | Multiply the live view scale by @factor@, clamped to
--   [base/1000, base*1000]. Zooming *in* uses a factor < 1 (fewer metres per
--   pixel); zooming out uses a factor > 1. Clamping relative to the base
--   scale keeps the limits sensible whatever the scenario's scale.
zoomBy :: Double -> SimState -> SimState
zoomBy factor s =
  let lo     = simBaseScale s / 1000
      hi     = simBaseScale s * 1000
      scaled = simViewScale s * factor
  in s { simViewScale = max lo (min hi scaled) }

-- | Restore the scenario's original view scale.
resetZoom :: SimState -> SimState
resetZoom s = s { simViewScale = simBaseScale s }

panBy :: Vec2 -> SimState -> SimState
panBy by s = 
  let 
    newPos = simViewCentre s .-. byScaled
    byScaled = by .* simViewScale s
  in s { simViewCentre = newPos }

-- | Restore the scenario's pan to origin.
resetPan :: SimState -> SimState
resetPan s = s { simViewCentre = zero }

speedUpBy :: Double -> SimState -> SimState
speedUpBy factor s =
  let before   = stepsPerFrame s
      lo       = 1
      hi       = defaultStepsPerFrame * 10
      naive    = floor (factor * fromIntegral before)
      nudge    = if factor > 1 then 1 else -1
      adjusted = if naive == before then before + nudge else naive
  in s { stepsPerFrame = max lo (min hi adjusted) }

-- | Restore the scenario's speed to default.
resetSpeed :: SimState -> SimState
resetSpeed s = s { stepsPerFrame = defaultStepsPerFrame }

-- | Flip the draw trails flag.
toggleTrails :: SimState -> SimState
toggleTrails s = s { drawTrails = not (drawTrails s) }

-- | Set the scenario's followed body. Rendering will centre the viewport on the followed body.
cycleFollowedBody :: SimState -> SimState
cycleFollowedBody s =
  case simFollow s of
    Nothing   -> s { simFollow = if bodyCount == 0 then Nothing else Just 0 }
    Just curr -> s { simFollow = Just ((curr + 1) `mod` bodyCount) }
  where
    bodyCount = length . bodies $ simWorld s
-- | Clear the followed body.
resetFollowedBody :: SimState -> SimState
resetFollowedBody s = s { simFollow = Nothing }
