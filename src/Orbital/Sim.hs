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

import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Maybe (mapMaybe)

import Orbital.Vec2
import Orbital.Body
import Orbital.Physics (step)
import Orbital.Collision (Cluster(..), clusterBody, clusterMembers, resolveCollisions)
import Orbital.Style (Style(..), Colour(..), addColours, scaleColour)
import Orbital.Trail
import Orbital.Scenario

-- | Number of past positions retained per body (~5 s at 60 fps).
trailLength :: Int
trailLength = 300

-- | Physics steps advanced per rendered frame (each uses the scenario's
--   fixed dt; more steps = faster motion without hurting stability).
defaultStepsPerFrame :: Int
defaultStepsPerFrame = 24

-- | Per-body data is keyed by 'bodyId', which stays stable when a merge removes
--   bodies; a body's position in @bodies simWorld@ does not.
data SimState = SimState
  { simWorld       :: !World
  , simTrails      :: !(Map BodyId Trail)
  , simGhostTrails :: ![(Style, Trail)]   -- trails of merged-away bodies, fading
  , simStyles      :: !(Map BodyId Style)
  , simG           :: !Double
  , simDt          :: !Double
  , simViewScale   :: !Double     -- metres per pixel (live; changed by zoom)
  , simBaseScale   :: !Double     -- the scenario's original metresPerPixel (for reset)
  , simSoftening   :: !Double     -- softening length passed to Physics.step
  , simPaused      :: !Bool       -- when True, advanceSim is a no-op
  , simViewCentre  :: !Vec2       -- centre of the viewport
  , stepsPerFrame  :: !Int        -- physics stepsPerFrame
  , drawTrails     :: !Bool
  , simFollow      :: Maybe BodyId  -- the followed body (survives merges)
  } deriving (Eq, Show)

-- | Build the initial simulation state from a parsed scenario. Each body's
--   trail is seeded with its starting position so a point shows at once.
--   Starts unpaused.
initSim :: Scenario -> SimState
initSim sc = SimState
  { simWorld       = World bs
  , simTrails      = Map.fromList
      [ (bodyId b, push (bodyPos b) (emptyTrail trailLength)) | b <- bs ]
  , simGhostTrails = []
  , simStyles      = Map.fromList (zip (map bodyId bs) (map specStyle specs))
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
    bs    = zipWith (\i b -> b { bodyId = BodyId i }) [0 ..] (map specBody specs)

-- | Advance the physics by 'stepsPerFrame' steps, then resolve collisions and
--   record a trail point per surviving body. A no-op while paused.
advanceSim :: SimState -> SimState
advanceSim s
  | simPaused s = s
  | otherwise   =
      let world' = iterate (step (simSoftening s) (simG s) (simDt s))
                           (simWorld s) !! stepsPerFrame s
      in mergeColliding world' s

-- | Merge colliding bodies and rebuild the per-body data around the survivors.
--   A merged body starts a fresh trail and wears a mass-weighted blend of its
--   members' colours; the bodies it replaces retire, their trails fading out as
--   ghosts in their own colours. Without collisions this just records one trail
--   point per body and ages any lingering ghosts.
mergeColliding :: World -> SimState -> SimState
mergeColliding world' s =
  s { simWorld       = World survivors
    , simTrails      = trails'
    , simGhostTrails = ghosts'
    , simStyles      = styles'
    , simFollow      = follow'
    }
  where
    resolved     = resolveCollisions (bodies world')
    survivors    = map clusterBody resolved
    survivingIds = Set.fromList (map bodyId survivors)

    -- A merged body starts a fresh trail; every other body keeps growing its own.
    trails' = Map.intersectionWith push newPos base
      where
        newPos = Map.fromList [ (bodyId b, bodyPos b) | b <- survivors ]
        base   = Map.fromList [ (bodyId b, emptyTrail trailLength)
                              | Fused b _ <- resolved ]
                   `Map.union` Map.restrictKeys (simTrails s) survivingIds

    -- The trail of every merged-away body becomes a ghost, in its own colour.
    -- Ghosts no longer grow: they fade one point per frame and drop once empty.
    newGhosts = concat
      [ Map.elems (Map.intersectionWith (,)
                     (Map.restrictKeys (simStyles s) ids)
                     (simTrails s))
      | Fused _ ms <- resolved
      , let ids = Set.fromList (NE.toList (bodyId <$> ms)) ]
    ghosts' = newGhosts ++ mapMaybe age (simGhostTrails s)
    age (st, tr) = let tr' = fade tr
                   in if null (trailPoints tr') then Nothing else Just (st, tr')

    -- A merged body wears the blend of its members' styles; others keep theirs.
    --
    -- Every 'Fused' member was a live body last frame, and 'simStyles' is
    -- rebuilt from exactly the live bodies each frame, so the intersection
    -- always covers 'ms' and the blend always happens. If it somehow did not,
    -- the survivor would fall back to the heaviest member's own style via the
    -- 'Map.union' below rather than lose its style altogether.
    styles' = blends `Map.union` Map.restrictKeys (simStyles s) survivingIds
      where
        blends = Map.fromList
          [ (bodyId b, blendStyles weighted)
          | Fused b ms <- resolved
          , let masses = Map.fromList
                  [ (bodyId m, bodyMass m) | m <- NE.toList ms ]
          , Just weighted <- [ NE.nonEmpty
              (Map.elems (Map.intersectionWith (,) masses (simStyles s))) ] ]

    -- Map each original body's id to its survivor's id, so a followed body that
    -- was absorbed transfers to its survivor instead of dangling.
    remap   = [ (bodyId m, bodyId (clusterBody c))
              | c <- resolved, m <- NE.toList (clusterMembers c) ]
    follow' = simFollow s >>= (`lookup` remap)

-- | Mass-weighted blend of a merged cluster's styles: colours averaged by mass,
--   display radius combined volume-additively, mirroring the physical radius.
blendStyles :: NonEmpty (Double, Style) -> Style
blendStyles weighted = Style blended radius
  where
    total   = sum (fst <$> weighted)
    blended = foldr (addColours . weigh) (Colour 0 0 0) weighted
    weigh (mass, Style c _) = c `scaleColour` realToFrac (mass / total)
    radius  = sum ((** 3) . styleRadius . snd <$> weighted) ** (1 / 3)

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
--   viewport on the followed body. 'simFollow' holds a 'BodyId', so cycling
--   walks the live id list: ids survive merges, list positions do not.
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
