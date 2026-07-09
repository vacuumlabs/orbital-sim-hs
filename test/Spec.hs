{-# LANGUAGE OverloadedStrings #-}

module Main where

import Test.Hspec
import Test.QuickCheck
import Data.Yaml (decodeThrow)
import qualified Data.ByteString.Char8 as BS
import Orbital.Vec2
import Orbital.Body
import Orbital.Physics
import Orbital.Scenario
import Orbital.Render (toScreen, formatSpeed, renderSim)
import Graphics.Gloss (Picture(Pictures, Translate))
import Orbital.Style
import Orbital.Trail
import Orbital.Sim

main :: IO ()
main = hspec $ do
  describe "Vec2" $ do
    it "adds componentwise" $
      Vec2 1 2 .+. Vec2 3 4 `shouldBe` Vec2 4 6
    it "subtracts componentwise" $
      Vec2 5 7 .-. Vec2 1 2 `shouldBe` Vec2 4 5
    it "scales by a scalar" $
      Vec2 1 2 .* 3 `shouldBe` Vec2 3 6
    it "computes the dot product" $
      Vec2 1 2 `dot` Vec2 3 4 `shouldBe` (11 :: Double)
    it "computes magnitude of (3,4) as 5" $
      magnitude (Vec2 3 4) `shouldBe` (5 :: Double)
    it "has a zero vector" $
      zero `shouldBe` Vec2 0 0

  describe "Body" $ do
    it "sums momentum (m*v) across all bodies" $ do
      let a = Body "A" 2 zero (Vec2 1 0)
          b = Body "B" 3 zero (Vec2 0 2)
      totalMomentum (World [a, b]) `shouldBe` Vec2 2 6
    it "has zero momentum for an empty world" $
      totalMomentum (World []) `shouldBe` zero

  describe "Physics.accelerations" $ do
    it "pulls two equal masses toward each other along the x-axis" $ do
      let a = Body "A" 1 (Vec2 (-1) 0) zero
          b = Body "B" 1 (Vec2   1  0) zero
          [accA, accB] = accelerations 0 1 [a, b]   -- (softening, G, bodies)
      -- A sits left of B, so A accelerates in +x and B in -x.
      vx accA > 0 `shouldBe` True
      vx accB < 0 `shouldBe` True

  describe "Physics.step (Velocity Verlet)" $ do
    it "conserves total momentum across a step" $
      property prop_momentumConserved

  describe "Scenario decoding" $ do
    it "decodes bodies with colour and radius" $ do
      let yaml = BS.unlines
            [ "gravity: 6.674e-11"
            , "timestep: 3600"
            , "metresPerPixel: 2.0e9"
            , "softening: 5.0"
            , "bodies:"
            , "  - name: Sun"
            , "    mass: 1.989e30"
            , "    position: [0.0, 0.0]"
            , "    velocity: [0.0, 0.0]"
            , "    colour: star-g"
            , "    radius: 12"
            , "  - name: Earth"
            , "    mass: 5.972e24"
            , "    position: [1.496e11, 0.0]"
            , "    velocity: [0.0, 29780.0]"
            , "    colour: blue"
            ]
      sc <- decodeThrow yaml :: IO Scenario
      scenarioG sc `shouldBe` 6.674e-11
      scenarioDt sc `shouldBe` 3600
      scenarioViewScale sc `shouldBe` 2.0e9
      scenarioSoftening sc `shouldBe` 5.0
      length (scenarioSpecs sc) `shouldBe` 2
      bodyName (specBody (head (scenarioSpecs sc))) `shouldBe` "Sun"
      styleRadius (specStyle (head (scenarioSpecs sc))) `shouldBe` 12
      -- Earth omitted radius -> default 4
      styleRadius (specStyle (scenarioSpecs sc !! 1)) `shouldBe` 4

    it "applies defaults for omitted optional fields" $ do
      let yaml = BS.unlines
            [ "gravity: 1.0"
            , "timestep: 1.0"
            , "bodies:"
            , "  - name: A"
            , "    mass: 1.0"
            , "    position: [0.0, 0.0]"
            , "    velocity: [0.0, 0.0]"
            ]
      sc <- decodeThrow yaml :: IO Scenario
      scenarioViewScale sc `shouldBe` 1.0e9
      scenarioSoftening sc `shouldBe` 0.0
      styleColour (specStyle (head (scenarioSpecs sc))) `shouldBe` defaultColour
      styleRadius (specStyle (head (scenarioSpecs sc))) `shouldBe` 4

    it "fails to decode an unknown colour name" $ do
      let yaml = BS.unlines
            [ "gravity: 1.0"
            , "timestep: 1.0"
            , "bodies:"
            , "  - name: A"
            , "    mass: 1.0"
            , "    position: [0.0, 0.0]"
            , "    velocity: [0.0, 0.0]"
            , "    colour: octarine"
            ]
      (decodeThrow yaml :: IO Scenario) `shouldThrow` anyException

  describe "Trail" $ do
    it "starts empty" $
      trailPoints (emptyTrail 3) `shouldBe` []
    it "prepends new points newest-first" $
      trailPoints (push (Vec2 2 0) (push (Vec2 1 0) (emptyTrail 5)))
        `shouldBe` [Vec2 2 0, Vec2 1 0]
    it "never exceeds its cap (drops the oldest)" $ do
      let t = foldl (flip push) (emptyTrail 2)
                    [Vec2 1 0, Vec2 2 0, Vec2 3 0]
      trailPoints t `shouldBe` [Vec2 3 0, Vec2 2 0]
    it "is bounded by its cap for any sequence of pushes" $
      property prop_trailBounded

  describe "Sim" $ do
    let spec p v = BodySpec (Body "b" 1.0e3 p v) (Style defaultColour 4)
        scn = Scenario
                { scenarioG         = 6.674e-11
                , scenarioDt        = 1.0
                , scenarioViewScale = 1.0e9
                , scenarioSoftening = 0.0
                , scenarioSpecs     =
                    [ spec (Vec2 (-1.0e3) 0) (Vec2 0 1)
                    , spec (Vec2   1.0e3  0) (Vec2 0 (-1)) ]
                }
    it "initSim starts unpaused with one trail point per body" $ do
      let s = initSim scn
      simPaused s `shouldBe` False
      map (length . trailPoints) (simTrails s) `shouldBe` [1, 1]
      length (simStyles s) `shouldBe` 2
    it "initSim starts with trails visible" $
      drawTrails (initSim scn) `shouldBe` True
    it "toggleTrails flips the drawTrails flag" $
      drawTrails (toggleTrails (initSim scn)) `shouldBe` False
    it "toggleTrails is its own inverse" $
      drawTrails (toggleTrails (toggleTrails (initSim scn))) `shouldBe` True
    it "cycleFollowedBody starts following the first body when nothing is followed" $
      simFollow (cycleFollowedBody (initSim scn)) `shouldBe` Just 0
    it "cycleFollowedBody advances to the next body" $
      simFollow (cycleFollowedBody (cycleFollowedBody (initSim scn))) `shouldBe` Just 1
    it "cycleFollowedBody wraps back to the first body after the last" $
      -- scn has 2 bodies: Nothing -> Just 0 -> Just 1 -> Just 0 (wraps)
      simFollow (cycleFollowedBody (cycleFollowedBody (cycleFollowedBody (initSim scn))))
        `shouldBe` Just 0
    it "cycleFollowedBody stays Nothing when there are no bodies" $ do
      let empty = (initSim scn) { simWorld = World [] }
      simFollow (cycleFollowedBody empty) `shouldBe` Nothing
    it "resetFollowedBody clears the followed body" $
      simFollow (resetFollowedBody (cycleFollowedBody (initSim scn))) `shouldBe` Nothing
    it "advanceSim records exactly one trail point per body per call" $ do
      let s  = initSim scn
          s' = advanceSim s
      map (length . trailPoints) (simTrails s') `shouldBe` [2, 2]
    it "advanceSim moves the bodies" $ do
      let s  = initSim scn
          s' = advanceSim s
      bodies (simWorld s') `shouldNotBe` bodies (simWorld s)
    it "advanceSim is a no-op while paused" $ do
      let s = togglePause (initSim scn)
      advanceSim s `shouldBe` s
    it "caps trail length at trailLength" $ do
      let s  = initSim scn
          s' = iterate advanceSim s !! (trailLength + 10)
      maximum (map (length . trailPoints) (simTrails s')) `shouldBe` trailLength
    it "togglePause flips the paused flag" $
      simPaused (togglePause (initSim scn)) `shouldBe` True
    it "zoomBy reduces the view scale when zooming in" $
      simViewScale (zoomBy 0.8 (initSim scn)) `shouldBe` (scenarioViewScale scn * 0.8)
    it "zoomBy round-trips with reciprocal factors" $
      simViewScale (zoomBy 1.25 (zoomBy 0.8 (initSim scn)))
        `shouldBe` scenarioViewScale scn
    it "zoomBy clamps at the lower bound (base / 1000)" $ do
      let s = iterate (zoomBy 0.8) (initSim scn) !! 100
      simViewScale s `shouldBe` (simBaseScale s / 1000)
    it "zoomBy clamps at the upper bound (base * 1000)" $ do
      let s = iterate (zoomBy 1.25) (initSim scn) !! 100
      simViewScale s `shouldBe` (simBaseScale s * 1000)
    it "resetZoom restores the base scale" $ do
      let s = resetZoom (zoomBy 0.8 (zoomBy 0.8 (initSim scn)))
      simViewScale s `shouldBe` simBaseScale s
    it "panBy moves the view centre scaled by the current view scale" $
      simViewCentre (panBy (Vec2 1 0) (initSim scn))
        `shouldBe` Vec2 (negate (scenarioViewScale scn)) 0
    it "panBy accumulates across multiple calls" $
      simViewCentre (panBy (Vec2 1 0) (panBy (Vec2 1 0) (initSim scn)))
        `shouldBe` Vec2 (negate (2 * scenarioViewScale scn)) 0
    it "panBy scales with zoom, so the same delta pans less when zoomed in" $ do
      let zoomed = zoomBy 0.8 (initSim scn)
      simViewCentre (panBy (Vec2 1 0) zoomed)
        `shouldBe` Vec2 (negate (simViewScale zoomed)) 0
    it "resetPan restores the view centre to zero" $ do
      let s = resetPan (panBy (Vec2 1 0) (initSim scn))
      simViewCentre s `shouldBe` zero
    it "speedUpBy increases stepsPerFrame when speeding up" $
      stepsPerFrame (speedUpBy 1.25 (initSim scn))
        `shouldBe` floor (1.25 * fromIntegral defaultStepsPerFrame :: Double)
    it "speedUpBy decreases stepsPerFrame when speeding down" $
      stepsPerFrame (speedUpBy 0.75 (initSim scn))
        `shouldBe` floor (0.75 * fromIntegral defaultStepsPerFrame :: Double)
    it "speedUpBy clamps at the upper bound (10x default)" $ do
      let s = iterate (speedUpBy 1.25) (initSim scn) !! 100
      stepsPerFrame s `shouldBe` defaultStepsPerFrame * 10
    it "speedUpBy clamps at the lower bound (1)" $ do
      let s = iterate (speedUpBy 0.75) (initSim scn) !! 100
      stepsPerFrame s `shouldBe` 1
    it "speedUpBy always changes stepsPerFrame by at least 1, unless already at a clamp bound" $
      -- 1 is the lowest reachable value (speedUpBy's own lower clamp), so
      -- that's the domain to sweep -- 0 is never a value speedUpBy produces.
      forAll (choose (1, defaultStepsPerFrame * 10)) $ \before ->
        let base = (initSim scn) { stepsPerFrame = before }
            hi   = defaultStepsPerFrame * 10
            up   = stepsPerFrame (speedUpBy 1.25 base)
            down = stepsPerFrame (speedUpBy 0.75 base)
        in (up /= before || before == hi) && (down /= before || before == 1)
    it "resetSpeed restores stepsPerFrame to the default" $ do
      let s = resetSpeed (speedUpBy 1.25 (speedUpBy 1.25 (initSim scn)))
      stepsPerFrame s `shouldBe` defaultStepsPerFrame

  describe "Style.colourByName" $ do
    it "resolves a stellar (MK class) colour name" $
      colourByName "star-g" `shouldSatisfy` (/= Nothing)
    it "resolves a generic planet colour name" $
      colourByName "blue" `shouldSatisfy` (/= Nothing)
    it "returns Nothing for an unknown name" $
      colourByName "octarine" `shouldBe` Nothing
    it "has white as the default colour" $
      defaultColour `shouldBe` Colour 1 1 1
    it "has a default radius of 4" $
      defaultRadius `shouldBe` 4

  describe "Render.toScreen" $ do
    it "scales simulation metres down to screen pixels" $
      -- With 1e9 metres per pixel, 1.496e11 m -> 149.6 px.
      toScreen 1.0e9 zero (Vec2 1.496e11 0) `shouldBe` (149.6, 0.0)
    it "maps the origin to the screen centre" $
      toScreen 1.0e9 zero zero `shouldBe` (0.0, 0.0)
    it "renders a body at the view centre at the screen origin" $
      -- Sim.hs documents simViewCentre as "centre of the viewport" -- a
      -- body sitting exactly there should map to screen (0,0) regardless
      -- of where the viewport itself has been panned to.
      toScreen 1.0e9 (Vec2 5.0e10 0) (Vec2 5.0e10 0) `shouldBe` (0.0, 0.0)

  describe "Render.formatSpeed" $ do
    it "formats m/s as km/s with one decimal" $
      formatSpeed 29780 `shouldBe` "29.8 km/s"
    it "formats zero" $
      formatSpeed 0 `shouldBe` "0.0 km/s"

  describe "Render.renderSim trail visibility" $ do
    let spec' = BodySpec (Body "b" 1.0 zero zero) (Style defaultColour 4)
        scn'  = Scenario 1.0 1.0 1.0e9 0.0 [spec']
    it "includes a trails layer, bodies, and the legend when drawTrails is True" $
      case renderSim (initSim scn') of
        Pictures ps -> length ps `shouldBe` 3
        other       -> expectationFailure ("expected a Pictures node, got " ++ show other)
    it "omits the trails layer when drawTrails is False" $
      case renderSim (toggleTrails (initSim scn')) of
        Pictures ps -> length ps `shouldBe` 2
        other       -> expectationFailure ("expected a Pictures node, got " ++ show other)

  describe "Render.renderSim follow-body centring" $ do
    let specA = BodySpec (Body "A" 1.0 (Vec2 100 200) zero) (Style defaultColour 4)
        specB = BodySpec (Body "B" 1.0 (Vec2 (-50) 30) zero) (Style defaultColour 4)
        scnF  = Scenario 1.0 1.0 1.0e9 0.0 [specA, specB]
        -- Hide trails so renderSim's top-level Pictures list has a fixed,
        -- predictable shape: [bodiesPic, legendPic].
        firstBodyOffset s = case renderSim (toggleTrails s) of
          Pictures (Pictures (Translate px py _ : _) : _) -> (px, py)
          other -> error ("unexpected picture shape: " ++ show other)
    it "centres the view exactly on the followed body" $
      -- Following body A means A's own screen position must be (0,0),
      -- since toScreen subtracts the view centre before scaling.
      firstBodyOffset (cycleFollowedBody (initSim scnF)) `shouldBe` (0.0, 0.0)
    it "does not centre on a body when nothing is followed" $
      firstBodyOffset (initSim scnF) `shouldNotBe` (0.0, 0.0)

  describe "Example scenarios load" $ do
    let scenarios =
          [ "scenarios/solar-system.yaml"
          , "scenarios/pluto-charon.yaml"
          , "scenarios/jupiter-moons.yaml"
          , "scenarios/figure-eight.yaml"
          , "scenarios/alpha-centauri.yaml"
          , "scenarios/kepler-16.yaml"
          , "scenarios/16-cygni.yaml"
          , "scenarios/tau-ceti.yaml" ]
    mapM_ (\path ->
      it ("decodes " ++ path) $ do
        result <- loadScenario path
        case result of
          Left err -> expectationFailure (show err)
          Right sc -> length (scenarioSpecs sc) `shouldSatisfy` (> 0))
      scenarios

-- Top-level helpers for the property test ------------------------------------

prop_trailBounded :: Int -> [(Double, Double)] -> Bool
prop_trailBounded n pairs =
  let cap = 1 + (abs n `mod` 50)            -- a positive cap, 1..50
      t   = foldl (\tr (x, y) -> push (Vec2 x y) tr) (emptyTrail cap) pairs
  in length (trailPoints t) <= cap

prop_momentumConserved :: World -> Property
prop_momentumConserved w =
  let g  = 6.674e-11
      dt = 100
      p0 = totalMomentum w
      p1 = totalMomentum (step 0 g dt w)             -- (softening, G, dt, world)
  in counterexample (show (p0, p1)) (p0 ~== p1)

-- Approximate vector equality for floating-point comparisons.
(~==) :: Vec2 -> Vec2 -> Bool
a ~== b = magnitude (a .-. b) <= 1e-6 * (1 + magnitude a + magnitude b)

instance Arbitrary Vec2 where
  arbitrary = Vec2 <$> coord <*> coord
    where coord = choose (-1.0e3, 1.0e3)

instance Arbitrary Body where
  arbitrary = (Body "b"
    <$> choose (1.0e3, 1.0e6))   -- positive mass
    <*> arbitrary
    <*> arbitrary

instance Arbitrary World where
  arbitrary = World <$> resize 5 (listOf arbitrary)
