-- | The effectful shell. It performs the only IO in the program: reading
--   command-line args, loading the YAML scenario, and handing pure
--   step/render functions to gloss's 'simulate' loop.
module Main where

import Graphics.Gloss (Display(InWindow), black, simulate)
import System.Environment (getArgs)
import System.Exit (exitFailure)

import Orbital.Scenario (loadScenario, toWorld, Scenario(..))
import Orbital.Physics (step)
import Orbital.Render (render)

-- | Metres per pixel. The Earth's orbit (~1.5e11 m) maps to ~150 px.
metresPerPixel :: Double
metresPerPixel = 1.0e9

-- | How many physics steps to advance per rendered frame. More steps =
--   faster-looking orbits without sacrificing integrator stability (each
--   individual step still uses the scenario's fixed dt).
stepsPerFrame :: Int
stepsPerFrame = 24

main :: IO ()
main = do
  args <- getArgs
  let path = case args of
               (p:_) -> p
               []    -> "scenarios/solar-system.yaml"
  result <- loadScenario path
  case result of
    Left err -> do
      putStrLn ("Failed to load scenario '" ++ path ++ "':")
      putStrLn (show err)
      exitFailure
    Right sc -> do
      let world  = toWorld sc
          -- Advance the world by `stepsPerFrame` fixed-dt steps. We ignore
          -- gloss's variable wall-clock dt on purpose: a fixed physics dt
          -- keeps the integrator stable regardless of frame rate.
          advance _viewport _wallClockDt w =
            iterate (step (scenarioG sc) (scenarioDt sc)) w !! stepsPerFrame
      simulate
        (InWindow "Orbital Sim" (800, 800) (100, 100))
        black
        60                 -- frames per second
        world
        (render metresPerPixel)
        advance
