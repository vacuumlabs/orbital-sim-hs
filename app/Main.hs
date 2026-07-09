-- | The effectful shell. It performs the only IO in the program: reading
--   command-line args, loading the YAML scenario, and handing pure
--   step/render/event functions to gloss's 'play' loop.
--
--   We use 'play' rather than 'simulate' because it accepts an event
--   handler — that is how the spacebar pause toggle is wired in.
module Main where

import Graphics.Gloss (Display(InWindow), black)
import Graphics.Gloss.Interface.Pure.Game
  ( play, Event(EventKey), Key(SpecialKey, Char), SpecialKey(KeySpace, KeyLeft, KeyRight, KeyDown, KeyUp, KeyTab)
  , KeyState(Down) )
import System.Environment (getArgs)
import System.Exit (exitFailure)

import Orbital.Scenario (loadScenario)
import Orbital.Sim (SimState, initSim, advanceSim, togglePause, zoomBy, resetZoom, panBy, resetPan, speedUpBy, resetSpeed, toggleTrails, cycleFollowedBody, resetFollowedBody)
import Orbital.Vec2
import Orbital.Render (renderSim, windowSize)

handleEvent :: Event -> SimState -> SimState
handleEvent (EventKey (SpecialKey KeySpace) Down _ _) = togglePause
handleEvent (EventKey (Char '+') Down _ _)            = zoomBy 0.8   -- zoom in
handleEvent (EventKey (Char '=') Down _ _)            = zoomBy 0.8   -- zoom in, without requiring shift for + key
handleEvent (EventKey (Char '-') Down _ _)            = zoomBy 1.25  -- zoom out
handleEvent (EventKey (Char '.') Down _ _)            = resetZoom . resetPan . resetSpeed . resetFollowedBody 
handleEvent (EventKey (SpecialKey KeyLeft) Down _ _)  = panBy (Vec2 30 0)
handleEvent (EventKey (SpecialKey KeyRight) Down _ _) = panBy (Vec2 (-30) 0)
handleEvent (EventKey (SpecialKey KeyUp) Down _ _)    = panBy (Vec2 0 (-30))
handleEvent (EventKey (SpecialKey KeyDown) Down _ _)  = panBy (Vec2 0 30)
handleEvent (EventKey (Char '[') Down _ _)            = speedUpBy 0.75
handleEvent (EventKey (Char ']') Down _ _)            = speedUpBy 1.25
handleEvent (EventKey (Char 't') Down _ _)            = toggleTrails
handleEvent (EventKey (SpecialKey KeyTab) Down _ _)   = cycleFollowedBody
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
      print err
      exitFailure
    Right scenario -> do
      let (w, h) = windowSize
      play
        (InWindow "Orbital Sim" (w, h) (100, 100))
        black
        60                          -- frames per second
        (initSim scenario)
        renderSim
        handleEvent
        -- gloss passes a variable wall-clock dt; we ignore it and advance a
        -- fixed number of fixed-dt physics steps, for a stable integrator.
        (\_dt s -> advanceSim s)
