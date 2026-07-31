-- | Display attributes for a body: colour and on-screen radius.
--
--   Deliberately gloss-free — colours are stored as plain RGB triples and
--   only 'Orbital.Render' converts them to gloss 'Color' values. This keeps
--   the configuration and simulation layers independent of the graphics
--   library.
module Orbital.Style
  ( Colour(..)
  , Style(..)
  , addColours
  , scaleColour
  , defaultColour
  , defaultRadius
  , colourByName
  ) where

-- | An RGB colour, each channel in the range 0..1.
data Colour = Colour !Float !Float !Float
  deriving (Eq, Show)

-- | How a body is drawn: its colour and radius in screen pixels.
data Style = Style
  { styleColour :: !Colour
  , styleRadius :: !Float
  } deriving (Eq, Show)

-- | Channel-wise addition, clamped to 0..1 so the result is always a
--   representable colour: channels saturate instead of overflowing.
addColours :: Colour -> Colour -> Colour
addColours (Colour r1 g1 b1) (Colour r2 g2 b2) =
  Colour (clamp01 (r1 + r2)) (clamp01 (g1 + g2)) (clamp01 (b1 + b2))

-- | Scale every channel by a factor, clamped to 0..1.
scaleColour :: Colour -> Float -> Colour
scaleColour (Colour r g b) k =
  Colour (clamp01 (r * k)) (clamp01 (g * k)) (clamp01 (b * k))

-- | Hold a channel inside the representable 0..1 range.
clamp01 :: Float -> Float
clamp01 = max 0 . min 1

-- | Default colour when a body omits @colour@: white.
defaultColour :: Colour
defaultColour = Colour 1 1 1

-- | Default display radius (px) when a body omits @radius@.
defaultRadius :: Float
defaultRadius = 4

-- | Look up a named colour. Names fall into two groups:
--
--     * Stellar colours by Morgan–Keenan spectral class (@star-o@ … @star-m@),
--       running from hot blue stars to cool red ones. The RGB values are
--       approximate true colours for each class.
--     * Generic planet colours.
--
--   Returns 'Nothing' for an unknown name so the caller can report it.
colourByName :: String -> Maybe Colour
colourByName name = lookup name palette

palette :: [(String, Colour)]
palette =
  [ -- Stellar (Morgan–Keenan classes), approximate true colours.
    ("star-o", rgb 155 176 255)   -- O: blue
  , ("star-b", rgb 170 191 255)   -- B: blue-white
  , ("star-a", rgb 213 224 255)   -- A: white
  , ("star-f", rgb 249 245 235)   -- F: yellow-white
  , ("star-g", rgb 255 244 180)   -- G: yellow (our Sun)
  , ("star-k", rgb 255 198 120)   -- K: orange
  , ("star-m", rgb 255 150 110)   -- M: red-orange
    -- Generic planet colours.
  , ("red",     rgb 220  60  60)
  , ("orange",  rgb 230 140  40)
  , ("yellow",  rgb 230 220  60)
  , ("green",   rgb  70 190  90)
  , ("cyan",    rgb  80 210 210)
  , ("blue",    rgb  70 120 230)
  , ("violet",  rgb 160  90 220)
  , ("magenta", rgb 220  80 200)
  , ("grey",    rgb 160 160 160)
  , ("brown",   rgb 150 100  60)
  , ("white",   rgb 255 255 255)
  ]

-- | Converts from 0..255 based representation to 0..1 floating point colour representation
rgb :: Float -> Float -> Float -> Colour
rgb r g b = Colour (r / 255) (g / 255) (b / 255)
