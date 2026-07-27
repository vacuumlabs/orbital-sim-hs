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

import Data.Maybe (mapMaybe)

import Orbital.Vec2
import Orbital.Body
import Orbital.Physics (step)
import Orbital.Collision (resolveCollisions)
import Orbital.Style (Style(..), Colour(..))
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
--   @bodies simWorld@. A merge removes bodies, so 'advanceSim' rebuilds all
--   three lists together from the surviving clusters to keep them aligned.
--
--   Since a body's list position is not stable across merges, 'simFollow' holds
--   a 'bodyId' rather than an index, so a followed body survives a merge.
data SimState = SimState
  { simWorld       :: !World
  , simTrails      :: ![Trail]    -- index-aligned with bodies simWorld
  , simGhostTrails :: ![(Style, Trail)]  -- trails of merged-away bodies, fading
  , simStyles      :: ![Style]    -- index-aligned with bodies simWorld
  , simG           :: !Double
  , simDt          :: !Double
  , simViewScale   :: !Double     -- metres per pixel (live; changed by zoom)
  , simBaseScale   :: !Double     -- the scenario's original metresPerPixel (for reset)
  , simSoftening   :: !Double     -- softening length passed to Physics.step
  , simPaused      :: !Bool       -- when True, advanceSim is a no-op
  , simViewCentre  :: !Vec2       -- centre of the viewport
  , stepsPerFrame  :: !Int        -- physics stepsPerFrame
  , drawTrails     :: !Bool
  , simFollow      :: Maybe Int   -- bodyId of the followed body (survives merges)
  } deriving (Eq, Show)

-- | Build the initial simulation state from a parsed scenario. Each body's
--   trail is seeded with its starting position so a point shows at once.
--   Starts unpaused.
initSim :: Scenario -> SimState
initSim sc = SimState
  { simWorld       = World bs
  , simTrails      = [ push (bodyPos b) (emptyTrail trailLength) | b <- bs ]
  , simGhostTrails = []
  , simStyles      = map specStyle specs
  , simG           = scenarioG sc
  , simDt          = scenarioDt sc
  , simViewScale   = scenarioViewScale sc
  , simBaseScale   = scenarioViewScale sc
  , simSoftening   = scenarioSoftening sc
  , simPaused      = False
  , simViewCentre  = zero
  , stepsPerFrame  = defaultStepsPerFrame
  , drawTrails     = True
  , simFollow      = Nothing
  }
  where
    specs = scenarioSpecs sc
    -- Give each body a stable id; from here on the id, not the list index,
    -- identifies a body across merges.
    bs    = zipWith (\i b -> b { bodyId = i }) [0 ..] (map specBody specs)

-- | Advance the physics by 'stepsPerFrame' steps, then resolve collisions and
--   record a trail point per surviving body. A no-op while paused.
advanceSim :: SimState -> SimState
advanceSim s
  | simPaused s = s
  | otherwise   =
      let world' = iterate (step (simSoftening s) (simG s) (simDt s))
                           (simWorld s) !! stepsPerFrame s
      in mergeColliding world' s

-- | Merge colliding bodies and rebuild the aligned presentation lists from the
--   surviving clusters. Each survivor keeps the trail of the member it carries
--   on from (the heaviest — with the merged position pushed on) and a
--   mass-weighted blend of the cluster's colours; every absorbed member's trail
--   lives on as a fading ghost; and the followed id is remapped to whichever
--   survivor absorbed it. With no collisions every cluster is a singleton, so
--   this just pushes one trail point per body and ages any lingering ghosts.
mergeColliding :: World -> SimState -> SimState
mergeColliding world' s =
  s { simWorld       = World (map fst resolved)
    , simTrails      = trails'
    , simGhostTrails = ghosts'
    , simStyles      = styles'
    , simFollow      = follow'
    }
  where
    oldBodies = bodies world'
    resolved  = resolveCollisions oldBodies      -- [(survivor, memberIndices)]

    -- The member the survivor carries on from: its trail continues and it is
    -- kept out of the ghosts. Collision already chose the survivor (its bodyId
    -- is that member's), so we read that decision back by matching the id rather
    -- than recomputing "heaviest" here — the choice lives in one place.
    keptIndex survivor members =
      case [ m | m <- members, bodyId (oldBodies !! m) == bodyId survivor ] of
        (m : _) -> m
        []      -> error "mergeColliding: survivor absent from its own cluster"

    trails' =
      [ push (bodyPos b) (simTrails s !! keptIndex b members)
      | (b, members) <- resolved ]

    -- Each absorbed member's trail becomes a ghost that no longer grows;
    -- existing ghosts fade one point per frame and drop once empty.
    newGhosts =
      [ (simStyles s !! m, simTrails s !! m)
      | (b, members) <- resolved
      , let kept = keptIndex b members
      , m <- members
      , m /= kept ]
    ghosts' = newGhosts ++ mapMaybe age (simGhostTrails s)
    age (st, tr) = let tr' = fade tr
                   in if null (trailPoints tr') then Nothing else Just (st, tr')

    styles' =
      [ blendStyles [ (bodyMass (oldBodies !! m), simStyles s !! m) | m <- members ]
      | (_, members) <- resolved ]

    -- Map each original body's id to its survivor's id, so a followed body that
    -- was absorbed transfers to its survivor instead of dangling.
    remap   = [ (bodyId (oldBodies !! m), bodyId b)
              | (b, members) <- resolved, m <- members ]
    follow' = simFollow s >>= (`lookup` remap)

-- | Mass-weighted blend of the styles of a merged cluster. A singleton is
--   returned verbatim (so an ordinary, non-colliding body keeps its exact
--   style); otherwise colours are averaged by mass and the display radius is
--   combined volume-additively, mirroring the physical radius merge.
blendStyles :: [(Double, Style)] -> Style
blendStyles [(_, st)] = st
blendStyles weighted  = Style blended radius
  where
    total = sum (map fst weighted)
    channel sel = realToFrac
      (sum [ w * realToFrac (sel c) | (w, Style c _) <- weighted ] / total)
    redOf   (Colour r _ _) = r
    greenOf (Colour _ g _) = g
    blueOf  (Colour _ _ b) = b
    blended = Colour (channel redOf) (channel greenOf) (channel blueOf)
    radius  = (sum [ styleRadius st ** 3 | (_, st) <- weighted ]) ** (1 / 3)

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

-- | Advance the followed body to the next one, by id. Rendering centres the
--   viewport on the followed body. Cycling over the live id list (rather than a
--   modular index) keeps working after merges have removed ids from the middle.
cycleFollowedBody :: SimState -> SimState
cycleFollowedBody s = s { simFollow = next }
  where
    ids = map bodyId $ bodies $ simWorld s
    next = case ids of
      []      -> Nothing
      (i0 : _) -> case simFollow s of
        Nothing  -> Just i0
        Just fid -> case dropWhile (/= fid) ids of
          (_ : y : _) -> Just y     -- the id after the current one
          _           -> Just i0    -- current is last (or gone): wrap round
-- | Clear the followed body.
resetFollowedBody :: SimState -> SimState
resetFollowedBody s = s { simFollow = Nothing }
