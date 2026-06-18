-- | The effectful shell. It performs the only IO in the program: reading
--   command-line args, loading the YAML scenario, and handing pure
--   step/render/event functions to gloss's 'play' loop.
--
--   We use 'play' rather than 'simulate' because it accepts an event
--   handler — that is how the spacebar pause toggle is wired in.
module Main where

import Graphics.Gloss (Display(InWindow), black)
import Graphics.Gloss.Interface.Pure.Game
  ( play, Event(EventKey), Key(SpecialKey), SpecialKey(KeySpace)
  , KeyState(Down) )
import System.Environment (getArgs)
import System.Exit (exitFailure)

import Orbital.Scenario (loadScenario)
import Orbital.Sim (SimState, initSim, advanceSim, togglePause)
import Orbital.Render (renderSim, windowSize)

-- | Physics steps advanced per rendered frame (each uses the scenario's
--   fixed dt; more steps = faster motion without hurting stability).
stepsPerFrame :: Int
stepsPerFrame = 24

-- | Spacebar toggles pause; every other event is ignored.
handleEvent :: Event -> SimState -> SimState
handleEvent (EventKey (SpecialKey KeySpace) Down _ _) = togglePause
handleEvent _                                         = id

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
      let (w, h) = windowSize
      play
        (InWindow "Orbital Sim" (w, h) (100, 100))
        black
        60                          -- frames per second
        (initSim sc)
        renderSim
        handleEvent
        -- gloss passes a variable wall-clock dt; we ignore it and advance a
        -- fixed number of fixed-dt physics steps, for a stable integrator.
        (\_dt s -> advanceSim stepsPerFrame s)
