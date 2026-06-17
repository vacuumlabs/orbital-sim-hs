-- | Turning a 'World' into a gloss 'Picture'. The only non-pure thing here
--   is that the output type comes from gloss; no 'IO' is performed.
module Orbital.Render
  ( render
  , toScreen
  ) where

import Graphics.Gloss
import Orbital.Vec2
import Orbital.Body

-- | Convert a simulation position (metres) into screen coordinates
--   (pixels), given @metresPerPixel@. gloss puts the origin at the centre
--   of the window, which matches placing the system's centre there.
--   Returned as gloss's @Float@ pair.
toScreen :: Double -> Vec2 -> (Float, Float)
toScreen metresPerPixel (Vec2 x y) =
  ( realToFrac (x / metresPerPixel)
  , realToFrac (y / metresPerPixel) )

-- | Draw every body as a small white disc at its scaled position.
render :: Double -> World -> Picture
render metresPerPixel (World bs) = pictures (map draw bs)
  where
    draw b =
      let (px, py) = toScreen metresPerPixel (bodyPos b)
      in translate px py (color white (circleSolid 4))
