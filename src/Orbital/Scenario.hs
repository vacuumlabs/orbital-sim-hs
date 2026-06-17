{-# LANGUAGE OverloadedStrings #-}

-- | Loading initial conditions from a YAML file.
--
--   The @yaml@ package reuses aeson's 'FromJSON' typeclass: a YAML document
--   is parsed into the same 'Data.Aeson.Value' representation as JSON, then
--   decoded by the 'FromJSON' instances below. So although these are named
--   @FromJSON@, they drive YAML decoding.
module Orbital.Scenario
  ( Scenario(..)
  , loadScenario
  , toWorld
  ) where

import Data.Aeson (FromJSON(..), withObject, withArray, (.:))
import Data.Yaml (decodeFileEither, ParseException)
import qualified Data.Vector as V

import Orbital.Vec2
import Orbital.Body

-- | A parsed scenario: the gravitational constant to use, the fixed
--   physics timestep (seconds), and the initial bodies.
data Scenario = Scenario
  { scenarioG      :: Double
  , scenarioDt     :: Double
  , scenarioBodies :: [Body]
  } deriving (Eq, Show)

-- | Decode a 2-element YAML array @[x, y]@ into a 'Vec2'.
instance FromJSON Vec2 where
  parseJSON = withArray "Vec2" $ \arr ->
    case V.toList arr of
      [x, y] -> Vec2 <$> parseJSON x <*> parseJSON y
      _      -> fail "expected a 2-element array [x, y]"

-- | Decode a body object. This is the canonical applicative-style
--   instance: each field is pulled with (.:) and combined with <$>/<*>.
instance FromJSON Body where
  parseJSON = withObject "Body" $ \o -> Body
    <$> o .: "name"
    <*> o .: "mass"
    <*> o .: "position"
    <*> o .: "velocity"

instance FromJSON Scenario where
  parseJSON = withObject "Scenario" $ \o -> Scenario
    <$> o .: "gravity"
    <*> o .: "timestep"
    <*> o .: "bodies"

-- | Load and decode a scenario file. Errors are returned as values in
--   'Left' rather than thrown, so the caller decides how to react.
loadScenario :: FilePath -> IO (Either ParseException Scenario)
loadScenario = decodeFileEither

-- | Project the initial bodies into a simulation 'World'.
toWorld :: Scenario -> World
toWorld = World . scenarioBodies
