# Orbital Sim Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Build a readable Haskell app that simulates gravitational orbits and renders them in a graphical window, designed as a learning vehicle for idiomatic real-world Haskell.

**Architecture:** Pure core (`Vec2` → `Body` → `Physics`) with an effectful shell (`Main` loads YAML and launches gloss). The simulation step is a pure `World -> World`. Configuration is decoded from YAML via aeson's `FromJSON` typeclass. Physical invariants are checked with property-based tests.

**Tech Stack:** GHC + Cabal, `gloss` (graphics), `yaml`/`aeson` (config), `hspec` + `QuickCheck` (tests).

---

## File Structure

| File | Responsibility |
|------|----------------|
| `orbital-sim.cabal` | Project definition: library, executable, test-suite, deps |
| `src/Orbital/Vec2.hs` | 2D vector type + pure vector math |
| `src/Orbital/Body.hs` | `Body` & `World` domain types; aggregate helpers |
| `src/Orbital/Physics.hs` | Gravity + Velocity Verlet integrator (pure) |
| `src/Orbital/Scenario.hs` | YAML config types + `FromJSON` instances + loader |
| `src/Orbital/Render.hs` | `World -> gloss Picture` |
| `app/Main.hs` | IO shell: args, load YAML, launch gloss loop |
| `scenarios/solar-system.yaml` | Example initial conditions |
| `test/Spec.hs` | hspec + QuickCheck suite |

Dependencies point inward only. The library exposes the `Orbital.*` modules; both the executable and the test-suite depend on the library.

---

## Task 1: Project scaffolding (gets the project building)

**Files:**
- Create: `orbital-sim.cabal`
- Create: `src/Orbital/Vec2.hs` (stub)
- Create: `app/Main.hs` (stub)
- Create: `test/Spec.hs` (stub)
- Create: `cabal.project` (optional, pins local package)

- [ ] **Step 1: Create the cabal file**

Create `orbital-sim.cabal`:

```cabal
cabal-version:      2.4
name:               orbital-sim
version:            0.1.0.0
synopsis:           A small N-body orbital mechanics simulator (learning project)
build-type:         Simple

common warnings
    ghc-options: -Wall

library
    import:           warnings
    hs-source-dirs:   src
    exposed-modules:  Orbital.Vec2
                      Orbital.Body
                      Orbital.Physics
                      Orbital.Scenario
                      Orbital.Render
    build-depends:    base >=4.14 && <5
                    , yaml
                    , aeson
                    , gloss
    default-language: Haskell2010

executable orbital-sim
    import:           warnings
    hs-source-dirs:   app
    main-is:          Main.hs
    build-depends:    base
                    , orbital-sim
                    , gloss
    default-language: Haskell2010

test-suite orbital-sim-test
    import:           warnings
    type:             exitcode-stdio-1.0
    hs-source-dirs:   test
    main-is:          Spec.hs
    build-depends:    base
                    , orbital-sim
                    , hspec
                    , QuickCheck
    default-language: Haskell2010
```

- [ ] **Step 2: Create stub modules**

Create `src/Orbital/Vec2.hs`:

```haskell
module Orbital.Vec2 where

-- Stub; replaced in Task 2.
placeholder :: Int
placeholder = 0
```

Create `app/Main.hs`:

```haskell
module Main where

main :: IO ()
main = putStrLn "orbital-sim"
```

Create `test/Spec.hs`:

```haskell
module Main where

main :: IO ()
main = putStrLn "no tests yet"
```

- [ ] **Step 3: Verify it builds**

Run: `cabal build all`
Expected: builds successfully (downloads `gloss`, `yaml`, `aeson`, `hspec`, `QuickCheck` on first run).

- [ ] **Step 4: Commit**

```bash
git add orbital-sim.cabal src/Orbital/Vec2.hs app/Main.hs test/Spec.hs
git commit -m "chore: scaffold cabal project with library, exe, and test-suite"
```

---

## Task 2: Vec2 — 2D vector math

**Files:**
- Modify: `src/Orbital/Vec2.hs`
- Modify: `test/Spec.hs`

- [ ] **Step 1: Write the failing tests**

Replace `test/Spec.hs` with:

```haskell
module Main where

import Test.Hspec
import Orbital.Vec2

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
```

- [ ] **Step 2: Run tests to verify they fail**

Run: `cabal test`
Expected: compile failure / FAIL — `Vec2`, `.+.`, etc. not defined.

- [ ] **Step 3: Implement Vec2**

Replace `src/Orbital/Vec2.hs` with:

```haskell
-- | A minimal 2D vector type and the arithmetic the simulator needs.
--   Everything here is pure and total.
module Orbital.Vec2
  ( Vec2(..)
  , (.+.), (.-.), (.*)
  , dot, magnitude, zero
  ) where

-- | A 2D vector. Strict fields keep the simulation from building up
--   thunks over many steps.
data Vec2 = Vec2 { vx :: !Double, vy :: !Double }
  deriving (Eq, Show)

infixl 6 .+., .-.   -- same precedence as (+)/(-)
infixl 7 .*         -- same precedence as (*)

-- | Vector addition.
(.+.) :: Vec2 -> Vec2 -> Vec2
Vec2 ax ay .+. Vec2 bx by = Vec2 (ax + bx) (ay + by)

-- | Vector subtraction.
(.-.) :: Vec2 -> Vec2 -> Vec2
Vec2 ax ay .-. Vec2 bx by = Vec2 (ax - bx) (ay - by)

-- | Scale a vector by a scalar.
(.*) :: Vec2 -> Double -> Vec2
Vec2 ax ay .* s = Vec2 (ax * s) (ay * s)

-- | Dot product.
dot :: Vec2 -> Vec2 -> Double
dot (Vec2 ax ay) (Vec2 bx by) = ax * bx + ay * by

-- | Euclidean length.
magnitude :: Vec2 -> Double
magnitude v = sqrt (v `dot` v)

-- | The zero vector (additive identity).
zero :: Vec2
zero = Vec2 0 0
```

- [ ] **Step 4: Run tests to verify they pass**

Run: `cabal test`
Expected: PASS (6 examples, 0 failures).

- [ ] **Step 5: Commit**

```bash
git add src/Orbital/Vec2.hs test/Spec.hs
git commit -m "feat: add Vec2 with vector arithmetic and unit tests"
```

---

## Task 3: Body & World domain types

**Files:**
- Create: `src/Orbital/Body.hs`
- Modify: `test/Spec.hs`

- [ ] **Step 1: Write the failing test**

Add the `Orbital.Body` import and a new describe block to `test/Spec.hs`. The file becomes:

```haskell
module Main where

import Test.Hspec
import Orbital.Vec2
import Orbital.Body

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
```

- [ ] **Step 2: Run test to verify it fails**

Run: `cabal test`
Expected: compile failure — `Body`, `World`, `totalMomentum` not defined.

- [ ] **Step 3: Implement Body**

Create `src/Orbital/Body.hs`:

```haskell
-- | The domain model: a celestial 'Body' and the 'World' of all bodies.
--   Both are immutable; a simulation step produces a brand-new 'World'.
module Orbital.Body
  ( Body(..)
  , World(..)
  , totalMomentum
  ) where

import Orbital.Vec2

-- | A single celestial body. Position and velocity are in SI units
--   (metres, metres/second); mass in kilograms.
data Body = Body
  { bodyName :: String
  , bodyMass :: !Double
  , bodyPos  :: !Vec2
  , bodyVel  :: !Vec2
  } deriving (Eq, Show)

-- | The whole simulation state: just the list of bodies.
newtype World = World { bodies :: [Body] }
  deriving (Eq, Show)

-- | Total linear momentum, Σ mᵢ·vᵢ. Conserved by the integrator, so it
--   makes an excellent test invariant (see test/Spec.hs).
totalMomentum :: World -> Vec2
totalMomentum (World bs) =
  foldr (\b acc -> acc .+. (bodyVel b .* bodyMass b)) zero bs
```

- [ ] **Step 4: Add the module to the cabal exposed-modules**

`Orbital.Body` is already listed under `exposed-modules` in Task 1's cabal file — no change needed. Confirm it is present.

- [ ] **Step 5: Run test to verify it passes**

Run: `cabal test`
Expected: PASS (8 examples, 0 failures).

- [ ] **Step 6: Commit**

```bash
git add src/Orbital/Body.hs test/Spec.hs
git commit -m "feat: add Body and World domain types with totalMomentum"
```

---

## Task 4: Physics — gravity and the Velocity Verlet integrator

**Files:**
- Create: `src/Orbital/Physics.hs`
- Modify: `test/Spec.hs`

- [ ] **Step 1: Write the failing tests (unit + property)**

Add imports and two describe blocks to `test/Spec.hs`. Add to the import list:

```haskell
import Orbital.Physics
import Test.QuickCheck
```

Add these describe blocks inside `main = hspec $ do` (after the `Body` block):

```haskell
  describe "Physics.accelerations" $ do
    it "pulls two equal masses toward each other along the x-axis" $ do
      let a = Body "A" 1 (Vec2 (-1) 0) zero
          b = Body "B" 1 (Vec2   1  0) zero
          [accA, accB] = accelerations 1 [a, b]
      -- A sits left of B, so A accelerates in +x and B in -x.
      vx accA > 0 `shouldBe` True
      vx accB < 0 `shouldBe` True

  describe "Physics.step (Velocity Verlet)" $ do
    it "conserves total momentum across a step" $
      property prop_momentumConserved

-- Helper definitions (place at top level, outside main):

prop_momentumConserved :: World -> Property
prop_momentumConserved w =
  let g  = 6.674e-11
      dt = 100
      p0 = totalMomentum w
      p1 = totalMomentum (step g dt w)
  in counterexample (show (p0, p1)) (p0 ~== p1)

-- Approximate vector equality for floating-point comparisons.
(~==) :: Vec2 -> Vec2 -> Bool
a ~== b = magnitude (a .-. b) <= 1e-6 * (1 + magnitude a + magnitude b)

instance Arbitrary Vec2 where
  arbitrary = Vec2 <$> coord <*> coord
    where coord = choose (-1.0e3, 1.0e3)

instance Arbitrary Body where
  arbitrary = Body
    <$> pure "b"
    <*> choose (1.0e3, 1.0e6)   -- positive mass
    <*> arbitrary
    <*> arbitrary

instance Arbitrary World where
  arbitrary = World <$> resize 5 (listOf arbitrary)
```

Note for the implementer: `prop_momentumConserved`, `(~==)`, and the
`Arbitrary` instances are top-level declarations — put them after the
`main` function, not inside the `do` block.

- [ ] **Step 2: Run tests to verify they fail**

Run: `cabal test`
Expected: compile failure — `accelerations` and `step` not defined.

- [ ] **Step 3: Implement Physics**

Create `src/Orbital/Physics.hs`:

```haskell
-- | The physics core: Newtonian gravity and a Velocity Verlet integrator.
--   Everything here is a pure function of the current 'World'.
module Orbital.Physics
  ( accelerations
  , step
  , softening
  ) where

import Orbital.Vec2
import Orbital.Body

-- | Softening length ε (metres). Added to r² so that two bodies passing
--   very close don't produce a near-infinite force (which would make the
--   simulation explode). A standard trick in N-body codes.
softening :: Double
softening = 1.0e7

-- | Acceleration on every body, in the same order as the input list.
--
--   For body i, we sum the gravitational pull of every *other* body j:
--
--       a_i = Σ_{j≠i}  G · m_j · (x_j - x_i) / (|x_j - x_i|² + ε²)^{3/2}
--
--   Newton's law gives force magnitude G·m_i·m_j / r²; dividing by m_i to
--   get acceleration cancels the body's own mass. The (…)^{3/2} denominator
--   bundles the 1/r² magnitude with the 1/r that normalises the direction
--   vector (x_j - x_i).
--
--   We index the bodies so we can skip a body's pull on itself without
--   relying on names or value-equality (two bodies could be identical).
accelerations :: Double -> [Body] -> [Vec2]
accelerations g bs = map accelOf indexed
  where
    indexed = zip [0 :: Int ..] bs

    accelOf (i, target) =
      foldr addPull zero [ o | (j, o) <- indexed, j /= i ]
      where
        addPull other acc =
          let d   = bodyPos other .-. bodyPos target  -- points target -> other
              r2  = (d `dot` d) + softening * softening
              -- G·m / r³  (the extra 1/r normalises d below)
              k   = g * bodyMass other / (r2 * sqrt r2)
          in acc .+. (d .* k)

-- | One step of Velocity Verlet over time @dt@ with gravitational constant
--   @g@. Given accelerations a(t):
--
--     1. x(t+dt) = x(t) + v(t)·dt + ½·a(t)·dt²
--     2. recompute a(t+dt) from the NEW positions
--     3. v(t+dt) = v(t) + ½·(a(t) + a(t+dt))·dt
--
--   Averaging the old and new acceleration in step 3 is what makes Verlet
--   conserve energy far better than plain Euler: orbits stay closed instead
--   of slowly spiralling outwards.
--
--   Because acceleration depends on *all* positions, we must advance every
--   position first (step 1), then recompute accelerations (step 2), then
--   advance every velocity (step 3). It cannot be done one body at a time —
--   immutable data makes this ordering explicit and hard to get wrong.
step :: Double -> Double -> World -> World
step g dt (World bs) = World advanced
  where
    aOld = accelerations g bs

    -- Step 1: advance positions using the old accelerations.
    moved = zipWith advancePos bs aOld
    advancePos b a =
      b { bodyPos = bodyPos b
                    .+. (bodyVel b .* dt)
                    .+. (a .* (0.5 * dt * dt)) }

    -- Step 2: accelerations at the new positions.
    aNew = accelerations g moved

    -- Step 3: advance velocities using the average of old and new accels.
    advanced = zipWith3 advanceVel moved aOld aNew
    advanceVel b a0 a1 =
      b { bodyVel = bodyVel b .+. ((a0 .+. a1) .* (0.5 * dt)) }
```

- [ ] **Step 4: Run tests to verify they pass**

Run: `cabal test`
Expected: PASS — the acceleration example passes and QuickCheck reports
"+++ OK, passed 100 tests" for momentum conservation.

- [ ] **Step 5: Commit**

```bash
git add src/Orbital/Physics.hs test/Spec.hs
git commit -m "feat: add gravity and Velocity Verlet integrator with property tests"
```

---

## Task 5: Scenario — YAML config decoding

**Files:**
- Create: `src/Orbital/Scenario.hs`
- Create: `scenarios/solar-system.yaml`
- Modify: `test/Spec.hs`

- [ ] **Step 1: Write the failing test**

Add to the imports of `test/Spec.hs`:

```haskell
import Orbital.Scenario
import Data.Yaml (decodeThrow)
import qualified Data.ByteString.Char8 as BS
```

Add `bytestring` to the test-suite `build-depends` in `orbital-sim.cabal`:

```cabal
test-suite orbital-sim-test
    ...
    build-depends:    base
                    , orbital-sim
                    , hspec
                    , QuickCheck
                    , yaml
                    , bytestring
```

Add this describe block inside `main = hspec $ do`:

```haskell
  describe "Scenario decoding" $ do
    it "decodes a small YAML scenario" $ do
      let yaml = BS.unlines
            [ "gravity: 6.674e-11"
            , "timestep: 3600"
            , "bodies:"
            , "  - name: Sun"
            , "    mass: 1.989e30"
            , "    position: [0.0, 0.0]"
            , "    velocity: [0.0, 0.0]"
            , "  - name: Earth"
            , "    mass: 5.972e24"
            , "    position: [1.496e11, 0.0]"
            , "    velocity: [0.0, 29780.0]"
            ]
      sc <- decodeThrow yaml :: IO Scenario
      scenarioG sc `shouldBe` 6.674e-11
      scenarioDt sc `shouldBe` 3600
      length (scenarioBodies sc) `shouldBe` 2
      bodyName (head (scenarioBodies sc)) `shouldBe` "Sun"
      bodyPos (scenarioBodies sc !! 1) `shouldBe` Vec2 1.496e11 0.0
```

- [ ] **Step 2: Run test to verify it fails**

Run: `cabal test`
Expected: compile failure — `Scenario`, `scenarioG`, etc. not defined.

- [ ] **Step 3: Implement Scenario**

Create `src/Orbital/Scenario.hs`:

```haskell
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
```

- [ ] **Step 4: Add library dependencies**

In `orbital-sim.cabal`, add `vector` to the **library** `build-depends`
(aeson and yaml are already there):

```cabal
library
    ...
    build-depends:    base >=4.14 && <5
                    , yaml
                    , aeson
                    , vector
                    , gloss
```

- [ ] **Step 5: Create the example scenario file**

Create `scenarios/solar-system.yaml`:

```yaml
# Gravitational constant (SI units: m^3 kg^-1 s^-2)
gravity: 6.674e-11
# Fixed physics timestep, in seconds (1 hour per step)
timestep: 3600
bodies:
  - name: Sun
    mass: 1.989e30
    position: [0.0, 0.0]
    velocity: [0.0, 0.0]
  - name: Earth
    mass: 5.972e24
    position: [1.496e11, 0.0]    # 1 AU from the Sun
    velocity: [0.0, 29780.0]     # mean orbital speed, m/s
  - name: Mars
    mass: 6.417e23
    position: [2.279e11, 0.0]
    velocity: [0.0, 24070.0]
```

- [ ] **Step 6: Run test to verify it passes**

Run: `cabal test`
Expected: PASS — the scenario decodes and all field assertions hold.

- [ ] **Step 7: Commit**

```bash
git add src/Orbital/Scenario.hs scenarios/solar-system.yaml orbital-sim.cabal test/Spec.hs
git commit -m "feat: add YAML scenario decoding and example solar system"
```

---

## Task 6: Render — World to gloss Picture

**Files:**
- Create: `src/Orbital/Render.hs`
- Modify: `test/Spec.hs`

Rendering is mostly gloss-typed and hard to assert on visually, so we test
only the pure coordinate scaling helper.

- [ ] **Step 1: Write the failing test**

Add to the imports of `test/Spec.hs`:

```haskell
import Orbital.Render (toScreen)
```

Add this describe block inside `main = hspec $ do`:

```haskell
  describe "Render.toScreen" $ do
    it "scales simulation metres down to screen pixels" $
      -- With 1e9 metres per pixel, 1.496e11 m -> 149.6 px.
      toScreen 1.0e9 (Vec2 1.496e11 0) `shouldBe` (149.6, 0.0)
    it "maps the origin to the screen centre" $
      toScreen 1.0e9 zero `shouldBe` (0.0, 0.0)
```

- [ ] **Step 2: Run test to verify it fails**

Run: `cabal test`
Expected: compile failure — `toScreen` not defined.

- [ ] **Step 3: Implement Render**

Create `src/Orbital/Render.hs`:

```haskell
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
```

- [ ] **Step 4: Run test to verify it passes**

Run: `cabal test`
Expected: PASS.

- [ ] **Step 5: Commit**

```bash
git add src/Orbital/Render.hs test/Spec.hs
git commit -m "feat: add gloss rendering with tested coordinate scaling"
```

---

## Task 7: Main — wire the IO shell and run

**Files:**
- Modify: `app/Main.hs`

This task is integration glue; it is verified by building and running the
app (no new automated tests).

- [ ] **Step 1: Implement Main**

Replace `app/Main.hs` with:

```haskell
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
```

- [ ] **Step 2: Build the executable**

Run: `cabal build orbital-sim`
Expected: builds with no warnings or errors.

- [ ] **Step 3: Run the app**

Run: `cabal run orbital-sim`
Expected: a window titled "Orbital Sim" opens on a black background with
white discs; the planets visibly orbit the Sun. Close the window to exit.

(If running headless, this step is a manual check to perform on a machine
with a display.)

- [ ] **Step 4: Verify the error path**

Run: `cabal run orbital-sim -- does-not-exist.yaml`
Expected: prints "Failed to load scenario 'does-not-exist.yaml':" with an
error and exits non-zero (no window).

- [ ] **Step 5: Commit**

```bash
git add app/Main.hs
git commit -m "feat: wire IO shell loading YAML and running the gloss loop"
```

---

## Task 8: README and final polish

**Files:**
- Create: `README.md`

- [ ] **Step 1: Write the README**

Create `README.md`:

```markdown
# orbital-sim

A small N-body orbital mechanics simulator written in Haskell as a learning
project. It loads initial conditions from a YAML file, integrates Newtonian
gravity with a Velocity Verlet integrator, and animates the result in a
window using `gloss`.

## Design

Pure core, effectful shell:

- `Orbital.Vec2` — 2D vector math
- `Orbital.Body` — `Body` and `World` domain types
- `Orbital.Physics` — gravity + Velocity Verlet integrator (pure)
- `Orbital.Scenario` — YAML decoding via aeson's `FromJSON`
- `Orbital.Render` — `World -> gloss Picture`
- `app/Main.hs` — the only `IO`: args, file load, gloss loop

## Build & run

```bash
cabal build all
cabal run orbital-sim                       # uses scenarios/solar-system.yaml
cabal run orbital-sim -- path/to/other.yaml # custom scenario
cabal test                                  # unit + property tests
```

## Scenario format

```yaml
gravity: 6.674e-11   # gravitational constant (SI)
timestep: 3600       # fixed physics step, seconds
bodies:
  - name: Sun
    mass: 1.989e30
    position: [0.0, 0.0]   # metres
    velocity: [0.0, 0.0]   # metres/second
```
```

- [ ] **Step 2: Final full check**

Run: `cabal build all && cabal test`
Expected: everything builds and all tests pass.

- [ ] **Step 3: Commit**

```bash
git add README.md
git commit -m "docs: add README with design overview and usage"
```

---

## Self-Review Notes

- **Spec coverage:** Vec2 (Task 2), Body/World + totalMomentum (Task 3),
  gravity + Verlet with softening and momentum property test (Task 4), YAML
  `FromJSON` decoding + Either error handling + example scenario (Task 5),
  render (Task 6), pure-core/IO-shell wiring with fixed dt and fallback path
  (Task 7), tests throughout (hspec + QuickCheck). All spec sections mapped.
- **Type consistency:** `step :: Double -> Double -> World -> World`,
  `accelerations :: Double -> [Body] -> [Vec2]`, `toScreen`/`render` take
  `metresPerPixel :: Double`, `loadScenario`/`toWorld`/`Scenario` fields
  used consistently across Tasks 4–7.
- **Note on `~==`:** defined in the test file (Task 4) for property tests.
```
