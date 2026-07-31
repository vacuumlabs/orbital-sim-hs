-- | Turning a 'SimState' into a gloss 'Picture'. This is the ONLY module
--   that depends on gloss for colour — our gloss-free 'Colour' is converted
--   to a gloss 'Color' here via 'toGloss'.
module Orbital.Render
  ( renderSim
  , toScreen
  , formatSpeed
  , windowSize
  ) where

import qualified Data.Map.Strict as Map

import Data.List (find)
import Graphics.Gloss
import Text.Printf (printf)

import Orbital.Vec2
import Orbital.Body
import Orbital.Style
import Orbital.Trail
import Orbital.Sim

-- | Window dimensions (px). Shared by 'Main' (to open the window) and the
--   legend layout (to find the top-right corner), so the two cannot drift.
windowSize :: (Int, Int)
windowSize = (800, 800)

-- | Convert a simulation position (metres) to screen coordinates (pixels)
--   given metres-per-pixel. gloss puts the origin at the window centre.
toScreen :: Double -> Vec2 -> Vec2 -> (Float, Float)
toScreen metresPerPixel (Vec2 centrex centrey) (Vec2 x y) =
  ( realToFrac ((x - centrex) / metresPerPixel)
  , realToFrac ((y - centrey) / metresPerPixel) )

-- | Format a speed in m/s as km/s with one decimal, e.g. 29780 -> "29.8 km/s".
formatSpeed :: Double -> String
formatSpeed mps = printf "%.1f km/s" (mps / 1000)

-- | Convert our gloss-free 'Colour' to a gloss 'Color' (fully opaque).
toGloss :: Colour -> Color
toGloss (Colour r g b) = makeColor r g b 1

-- | Render the whole scene back-to-front: trails, then bodies, then legend.
renderSim :: SimState -> Picture
renderSim s = pictures $ [trailsPic | drawTrails s] ++ [bodiesPic, legendPic]
  where
    vscale = simViewScale s
    bs     = bodies (simWorld s)
    -- simFollow holds a BodyId, and Sim remaps it onto the survivor when the
    -- followed body merges, so following carries through a collision. The
    -- fallback to the manual centre is defensive: only for an id that is not
    -- among the live bodies at all.
    centre = case simFollow s of
      Nothing  -> simViewCentre s
      Just fid -> maybe (simViewCentre s) bodyPos
                        (find ((== fid) . bodyId) bs)
    -- Each body with its style, matched up by id, in world order (the legend
    -- lists bodies in this order). Sim keeps simStyles keyed to exactly the live
    -- bodies, so the lookup always hits; a body without one would be invisible.
    styled = [ (b, st) | b <- bs, Just st <- [Map.lookup (bodyId b) (simStyles s)] ]

    -- Trails: a line through each body's past positions, in its colour. Ghost
    -- trails (merged-away bodies, fading out) are drawn the same way.
    drawTrail (st, tr) =
      color (toGloss (styleColour st))
            (line (map (toScreen vscale centre) (trailPoints tr)))
    trailsPic = pictures (map drawTrail (live ++ simGhostTrails s))
      where
        live = [ (st, tr)
               | (b, st) <- styled
               , Just tr <- [Map.lookup (bodyId b) (simTrails s)] ]

    -- Bodies: a filled disc of the body's radius and colour.
    bodiesPic = pictures
      [ let (px, py) = toScreen vscale centre (bodyPos b)
        in translate px py
                     (color (toGloss (styleColour st)) (circleSolid (styleRadius st)))
      | (b, st) <- styled ]

    -- Legend: fixed in the top-right corner (screen space). One row per
    -- body (swatch + name + speed), then a hint and a PAUSED marker.
    (w, h)   = windowSize
    legendX  = fromIntegral w / 2 - 150     -- inset from the right edge
    legendY  = fromIntegral h / 2 - 20      -- inset from the top edge
    rowGap   = 18

    -- gloss vector Text renders very large by default; scale it right down.
    label str = scale 0.1 0.1 (text str)

    legendPic = translate legendX legendY (pictures (bodyRows ++ footer))

    bodyRows =
      [ translate 0 (negate (rowGap * fromIntegral i)) (legendRow b st)
      | (i, (b, st)) <- zip [0 :: Int ..] styled ]

    legendRow b st = pictures
      [ color (toGloss (styleColour st)) (translate 0 4 (circleSolid 5))   -- swatch
      , translate 14 0
          (color white (label (bodyName b ++ "  " ++ formatSpeed (magnitude (bodyVel b))))) ]

    footer =
      let n         = length bs
          hintLines = [ "space pause", "+/- zoom", ". reset view", "arrows - pan", "[ / ] speed up/down", "t toggle trails", "tab - cycle followed body"]
          rowY i    = negate (rowGap * fromIntegral (n + i))
          hintPics  = [ translate 0 (rowY i) (color (greyN 0.7) (label line'))
                      | (i, line') <- zip [0 :: Int ..] hintLines ]
          pausedY   = rowY (length hintLines)
      in  hintPics
          ++ [ translate 0 pausedY (color red (label "PAUSED")) | simPaused s ]
