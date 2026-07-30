{-# LANGUAGE OverloadedStrings #-}

-- | Loading initial conditions from a YAML file.
--
--   The @yaml@ package reuses aeson's 'FromJSON' typeclass: a YAML document
--   is parsed into the same 'Data.Aeson.Value' representation as JSON, then
--   decoded by the 'FromJSON' instances below. So although these are named
--   @FromJSON@, they drive YAML decoding.
--
--   A 'BodySpec' bundles the physics 'Body' with its display 'Style'. The
--   two concerns share one YAML object but are kept separate in the types.
module Orbital.Scenario
  ( Scenario(..)
  , BodySpec(..)
  , loadScenario
  ) where

import Data.Aeson (FromJSON(..), withObject, withArray, (.:), (.:?), (.!=))
import Data.Yaml (decodeFileEither, ParseException)
import qualified Data.Vector as V

import Orbital.Vec2
import Orbital.Body
import Orbital.Style

-- | A body together with how it should be drawn.
data BodySpec = BodySpec
  { specBody  :: Body
  , specStyle :: Style
  } deriving (Eq, Show)

-- | A parsed scenario.
data Scenario = Scenario
  { scenarioG         :: Double   -- gravitational constant
  , scenarioDt        :: Double   -- fixed physics timestep (s)
  , scenarioViewScale :: Double   -- metres per pixel (default 1.0e9)
  , scenarioSoftening :: Double   -- softening length ε (default 0.0)
  , scenarioSpecs     :: [BodySpec]
  } deriving (Eq, Show)

-- | Decode a 2-element YAML array @[x, y]@ into a 'Vec2'.
instance FromJSON Vec2 where
  parseJSON = withArray "Vec2" $ \arr ->
    case V.toList arr of
      [x, y] -> Vec2 <$> parseJSON x <*> parseJSON y
      _      -> fail "expected a 2-element array [x, y]"

-- | Decode a body object into its physics fields and its display fields.
--   @colour@ is optional (defaults to white); an unrecognised colour name
--   is a decode error. @radius@ (display, screen pixels) is optional and
--   defaults to 'defaultRadius'. @bodyRadius@ (physical, metres — used for
--   collision detection) is optional and defaults to a mass-derived estimate.
--
--   Decoding fills the physics 'bodyId' with a placeholder (0);
--   'Orbital.Sim.initSim' mints the real, stable ids once the whole body list is
--   known, and is the only place that does.
instance FromJSON BodySpec where
  parseJSON = withObject "Body" $ \o -> do
    name     <- o .:  "name"
    mass     <- o .:  "mass"
    position <- o .:  "position"
    velocity <- o .:  "velocity"
    physRad  <- o .:? "bodyRadius" .!= radiusFromMass mass
    let body = Body (BodyId 0) name mass physRad position velocity
    cName  <- o .:? "colour"
    colour <- case cName of
                Nothing -> pure defaultColour
                Just s  -> maybe (fail ("unknown colour: " ++ s))
                                 pure (colourByName s)
    radius <- o .:? "radius" .!= defaultRadius
    pure (BodySpec body (Style colour radius))

instance FromJSON Scenario where
  parseJSON = withObject "Scenario" $ \o -> Scenario
    <$> o .:  "gravity"
    <*> o .:  "timestep"
    <*> o .:? "metresPerPixel" .!= 1.0e9
    <*> o .:? "softening"      .!= 0.0
    <*> o .:  "bodies"

-- | Load and decode a scenario file. Errors are returned as values in
--   'Left' rather than thrown, so the caller decides how to react.
loadScenario :: FilePath -> IO (Either ParseException Scenario)
loadScenario = decodeFileEither
