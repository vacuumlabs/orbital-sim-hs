# Orbital Sim — Visuals & Player Enhancements Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Add per-body colour/size, orbital trails, a live legend, a spacebar pause toggle, and a library of example scenarios to the orbital simulator.

**Architecture:** New gloss-free modules (`Style`, `Trail`, `Sim`) sit around the unchanged physics core; `Physics` gains a softening *parameter*; the gloss-animated model becomes `SimState` (world + trails + styles + config); `Main` switches from `simulate` to `play` for input handling. Pure logic stays unit/property tested; graphics stay confined to `Render`.

**Tech Stack:** GHC + Cabal, `gloss` (incl. `Graphics.Gloss.Interface.Pure.Game`), `yaml`/`aeson`, `hspec` + `QuickCheck`.

**Important execution note:** The TDD loop command is `cabal test`, which builds the **library + test-suite only** — it does *not* build the `orbital-sim` executable. `app/Main.hs` will not compile from Task 4 until it is rewritten in Task 7; this is expected. Do not run `cabal build all` until Task 7.

---

## File Structure

| File | Change | Responsibility |
|------|--------|----------------|
| `src/Orbital/Style.hs` | Create | Gloss-free display attributes: `Colour`, `Style`, palette |
| `src/Orbital/Trail.hs` | Create | Bounded position history (pure) |
| `src/Orbital/Physics.hs` | Modify | Softening becomes a parameter to `accelerations`/`step` |
| `src/Orbital/Scenario.hs` | Modify | Parse colour/radius/view-scale/softening; `BodySpec` |
| `src/Orbital/Sim.hs` | Create | `SimState`, `initSim`, `advanceSim`, `togglePause` |
| `src/Orbital/Render.hs` | Modify | `renderSim`, trails, sized/coloured bodies, legend |
| `app/Main.hs` | Modify | Switch to `play`; spacebar event handler |
| `scenarios/*.yaml` | Create/update | Four example scenarios |
| `orbital-sim.cabal` | Modify | Add `Orbital.Style`, `Orbital.Trail`, `Orbital.Sim` modules |
| `test/Spec.hs` | Modify | Tests for all the above |
| `README.md` | Modify | Document new features and controls |

---

## Task 1: Style module (colours & display attributes)

**Files:**
- Create: `src/Orbital/Style.hs`
- Modify: `orbital-sim.cabal`
- Modify: `test/Spec.hs`

- [ ] **Step 1: Register the module in cabal**

In `orbital-sim.cabal`, add `Orbital.Style` to the library `exposed-modules`
list so it reads:

```cabal
    exposed-modules:  Orbital.Vec2
                      Orbital.Body
                      Orbital.Physics
                      Orbital.Scenario
                      Orbital.Render
                      Orbital.Style
```

- [ ] **Step 2: Write the failing test**

Add to the imports at the top of `test/Spec.hs`:

```haskell
import Orbital.Style
```

Add this describe block inside `main = hspec $ do`:

```haskell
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
```

- [ ] **Step 3: Run test to verify it fails**

Run: `cabal test`
Expected: compile failure — `colourByName`, `Colour`, `defaultColour`,
`defaultRadius` not in scope.

- [ ] **Step 4: Implement Style**

Create `src/Orbital/Style.hs`:

```haskell
-- | Display attributes for a body: colour and on-screen radius.
--
--   Deliberately gloss-free — colours are stored as plain RGB triples and
--   only 'Orbital.Render' converts them to gloss 'Color' values. This keeps
--   the configuration and simulation layers independent of the graphics
--   library.
module Orbital.Style
  ( Colour(..)
  , Style(..)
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
  where
    rgb r g b = Colour (r / 255) (g / 255) (b / 255)
```

- [ ] **Step 5: Run test to verify it passes**

Run: `cabal test`
Expected: PASS (5 new examples).

- [ ] **Step 6: Commit**

```bash
git add orbital-sim.cabal src/Orbital/Style.hs test/Spec.hs
git commit -m "feat: add Style module with named colour palette"
```

---

## Task 2: Trail module (bounded position history)

**Files:**
- Create: `src/Orbital/Trail.hs`
- Modify: `orbital-sim.cabal`
- Modify: `test/Spec.hs`

- [ ] **Step 1: Register the module in cabal**

In `orbital-sim.cabal`, add `Orbital.Trail` to the library `exposed-modules`.

- [ ] **Step 2: Write the failing tests**

Add to the imports of `test/Spec.hs`:

```haskell
import Orbital.Trail
```

Add this describe block inside `main = hspec $ do`:

```haskell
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
```

Add this property test as a top-level declaration (after `main`):

```haskell
prop_trailBounded :: Int -> [(Double, Double)] -> Bool
prop_trailBounded n pairs =
  let cap = 1 + (abs n `mod` 50)            -- a positive cap, 1..50
      t   = foldl (\tr (x, y) -> push (Vec2 x y) tr) (emptyTrail cap) pairs
  in length (trailPoints t) <= cap
```

And register it inside `main` (in the `Trail` describe block):

```haskell
    it "is bounded by its cap for any sequence of pushes" $
      property prop_trailBounded
```

- [ ] **Step 3: Run tests to verify they fail**

Run: `cabal test`
Expected: compile failure — `emptyTrail`, `push`, `trailPoints` not in scope.

- [ ] **Step 4: Implement Trail**

Create `src/Orbital/Trail.hs`:

```haskell
-- | A bounded history of a body's past positions, used to draw orbit trails.
module Orbital.Trail
  ( Trail(..)
  , emptyTrail
  , push
  ) where

import Orbital.Vec2 (Vec2)

-- | Past positions, newest first. Never holds more than 'trailMax' points.
data Trail = Trail
  { trailMax    :: !Int
  , trailPoints :: ![Vec2]
  } deriving (Eq, Show)

-- | An empty trail that will retain at most @n@ points.
emptyTrail :: Int -> Trail
emptyTrail n = Trail n []

-- | Record a new position: prepend it (newest first), then drop anything
--   beyond the cap. 'take' keeps memory bounded no matter how long the sim
--   runs.
push :: Vec2 -> Trail -> Trail
push p (Trail n ps) = Trail n (take n (p : ps))
```

- [ ] **Step 5: Run tests to verify they pass**

Run: `cabal test`
Expected: PASS (4 new examples incl. the property).

- [ ] **Step 6: Commit**

```bash
git add orbital-sim.cabal src/Orbital/Trail.hs test/Spec.hs
git commit -m "feat: add bounded Trail with property test"
```

---

## Task 3: Make softening a parameter to Physics

**Files:**
- Modify: `src/Orbital/Physics.hs`
- Modify: `test/Spec.hs`

Softening changes from a hardcoded constant to a parameter so scenarios at
different scales can set it (the dimensionless figure-eight needs ε = 0).

- [ ] **Step 1: Update the existing Physics tests to the new signatures**

In `test/Spec.hs`, the `Physics.accelerations` example currently calls
`accelerations 1 [a, b]`. Change it to pass softening 0 first:

```haskell
          [accA, accB] = accelerations 0 1 [a, b]   -- (softening, G, bodies)
```

And in `prop_momentumConserved`, change the step call to pass softening 0:

```haskell
      p1 = totalMomentum (step 0 g dt w)             -- (softening, G, dt, world)
```

- [ ] **Step 2: Run tests to verify they fail**

Run: `cabal test`
Expected: FAIL — `accelerations`/`step` are applied to too many arguments
(old 2-/3-arg signatures).

- [ ] **Step 3: Update Physics to take softening as a parameter**

Replace `src/Orbital/Physics.hs` with:

```haskell
-- | The physics core: Newtonian gravity and a Velocity Verlet integrator.
--   Everything here is a pure function of the current 'World'.
module Orbital.Physics
  ( accelerations
  , step
  ) where

import Orbital.Vec2
import Orbital.Body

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
--   The softening length @eps@ is added to r² (the @ε²@ above). With eps = 0
--   this is exact Newtonian gravity; a positive eps caps the force at very
--   short range so a rare close encounter cannot blow the simulation up.
--   It is a parameter (not a constant) because the right value depends on
--   the scenario's length scale.
--
--   We index the bodies so we can skip a body's pull on itself without
--   relying on names or value-equality (two bodies could be identical).
accelerations :: Double -> Double -> [Body] -> [Vec2]
accelerations eps g bs = map accelOf indexed
  where
    indexed = zip [0 :: Int ..] bs

    accelOf (i, target) =
      foldr addPull zero [ o | (j, o) <- indexed, j /= i ]
      where
        addPull other acc =
          let d   = bodyPos other .-. bodyPos target  -- points target -> other
              r2  = (d `dot` d) + eps * eps
              -- G·m / r³  (the extra 1/r normalises d below)
              k   = g * bodyMass other / (r2 * sqrt r2)
          in acc .+. (d .* k)

-- | One step of Velocity Verlet over time @dt@ with gravitational constant
--   @g@ and softening length @eps@. Given accelerations a(t):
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
step :: Double -> Double -> Double -> World -> World
step eps g dt (World bs) = World advanced
  where
    aOld = accelerations eps g bs

    -- Step 1: advance positions using the old accelerations.
    moved = zipWith advancePos bs aOld
    advancePos b a =
      b { bodyPos = bodyPos b
                    .+. (bodyVel b .* dt)
                    .+. (a .* (0.5 * dt * dt)) }

    -- Step 2: accelerations at the new positions.
    aNew = accelerations eps g moved

    -- Step 3: advance velocities using the average of old and new accels.
    advanced = zipWith3 advanceVel moved aOld aNew
    advanceVel b a0 a1 =
      b { bodyVel = bodyVel b .+. ((a0 .+. a1) .* (0.5 * dt)) }
```

(Note: the `softening` constant and its export are removed.)

- [ ] **Step 4: Run tests to verify they pass**

Run: `cabal test`
Expected: PASS — acceleration example and the momentum property both pass.

- [ ] **Step 5: Commit**

```bash
git add src/Orbital/Physics.hs test/Spec.hs
git commit -m "refactor: make gravitational softening a parameter"
```

---

## Task 4: Extend Scenario (colour, radius, view scale, softening)

**Files:**
- Modify: `src/Orbital/Scenario.hs`
- Modify: `test/Spec.hs`

- [ ] **Step 1: Update the existing Scenario decoding test and add new cases**

In `test/Spec.hs`, replace the entire `describe "Scenario decoding"` block
with this expanded version (it now reads `scenarioSpecs`/`specBody`/
`specStyle` and checks the new fields/defaults):

```haskell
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
```

Make sure `import Orbital.Style` (added in Task 1) is present — this block
uses `defaultColour`, `styleColour`, `styleRadius`.

- [ ] **Step 2: Run tests to verify they fail**

Run: `cabal test`
Expected: compile failure — `scenarioSpecs`, `specBody`, `specStyle`,
`scenarioViewScale`, `scenarioSoftening` not in scope.

- [ ] **Step 3: Rewrite Scenario**

Replace `src/Orbital/Scenario.hs` with:

```haskell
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
--   is a decode error. @radius@ is optional (defaults to 'defaultRadius').
instance FromJSON BodySpec where
  parseJSON = withObject "Body" $ \o -> do
    body   <- Body <$> o .:  "name"
                   <*> o .:  "mass"
                   <*> o .:  "position"
                   <*> o .:  "velocity"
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
```

(Note: `toWorld` and the standalone `FromJSON Body` instance are removed;
`Sim.initSim` now builds the world from `BodySpec`s. The executable
`app/Main.hs` will not compile until Task 7 — expected, see the execution
note at the top.)

- [ ] **Step 4: Run tests to verify they pass**

Run: `cabal test`
Expected: PASS — all three Scenario cases pass (including the unknown-colour
`shouldThrow`).

- [ ] **Step 5: Commit**

```bash
git add src/Orbital/Scenario.hs test/Spec.hs
git commit -m "feat: parse colour, radius, view scale and softening from YAML"
```

---

## Task 5: Sim module (animated state, trails, pause)

**Files:**
- Create: `src/Orbital/Sim.hs`
- Modify: `orbital-sim.cabal`
- Modify: `test/Spec.hs`

- [ ] **Step 1: Register the module in cabal**

In `orbital-sim.cabal`, add `Orbital.Sim` to the library `exposed-modules`.

- [ ] **Step 2: Write the failing tests**

Add to the imports of `test/Spec.hs`:

```haskell
import Orbital.Sim
```

Add this describe block inside `main = hspec $ do`. It builds a `Scenario`
value directly (a two-body system) and exercises `initSim`/`advanceSim`/
`togglePause`:

```haskell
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
    it "advanceSim records exactly one trail point per body per call" $ do
      let s  = initSim scn
          s' = advanceSim 5 s
      map (length . trailPoints) (simTrails s') `shouldBe` [2, 2]
    it "advanceSim moves the bodies" $ do
      let s  = initSim scn
          s' = advanceSim 5 s
      bodies (simWorld s') `shouldNotBe` bodies (simWorld s)
    it "advanceSim is a no-op while paused" $ do
      let s = togglePause (initSim scn)
      advanceSim 5 s `shouldBe` s
    it "caps trail length at trailLength" $ do
      let s  = initSim scn
          s' = iterate (advanceSim 1) s !! (trailLength + 10)
      maximum (map (length . trailPoints) (simTrails s')) `shouldBe` trailLength
    it "togglePause flips the paused flag" $
      simPaused (togglePause (initSim scn)) `shouldBe` True
```

- [ ] **Step 3: Run tests to verify they fail**

Run: `cabal test`
Expected: compile failure — `initSim`, `advanceSim`, `togglePause`,
`SimState` accessors, `trailLength` not in scope.

- [ ] **Step 4: Implement Sim**

Create `src/Orbital/Sim.hs`:

```haskell
-- | The animated simulation state: the physics 'World' plus everything the
--   player needs on top of it (orbit trails, per-body styles, view scale,
--   pause flag). This — not 'World' — is what gloss animates.
module Orbital.Sim
  ( SimState(..)
  , trailLength
  , initSim
  , advanceSim
  , togglePause
  ) where

import Orbital.Body
import Orbital.Physics (step)
import Orbital.Style (Style)
import Orbital.Trail
import Orbital.Scenario

-- | Number of past positions retained per body (~5 s at 60 fps).
trailLength :: Int
trailLength = 300

-- | INVARIANT: 'simTrails' and 'simStyles' are index-aligned with
--   @bodies simWorld@. This holds because 'Physics.step' never adds,
--   removes, or reorders bodies — it maps over them with 'zipWith', so the
--   list keeps the same length and order forever.
data SimState = SimState
  { simWorld     :: !World
  , simTrails    :: ![Trail]    -- index-aligned with bodies simWorld
  , simStyles    :: ![Style]    -- index-aligned; static
  , simG         :: !Double
  , simDt        :: !Double
  , simViewScale :: !Double     -- metres per pixel
  , simSoftening :: !Double     -- softening length passed to Physics.step
  , simPaused    :: !Bool       -- when True, advanceSim is a no-op
  } deriving (Eq, Show)

-- | Build the initial simulation state from a parsed scenario. Each body's
--   trail is seeded with its starting position so a point shows at once.
--   Starts unpaused.
initSim :: Scenario -> SimState
initSim sc = SimState
  { simWorld     = World bs
  , simTrails    = [ push (bodyPos b) (emptyTrail trailLength) | b <- bs ]
  , simStyles    = map specStyle specs
  , simG         = scenarioG sc
  , simDt        = scenarioDt sc
  , simViewScale = scenarioViewScale sc
  , simSoftening = scenarioSoftening sc
  , simPaused    = False
  }
  where
    specs = scenarioSpecs sc
    bs    = map specBody specs

-- | Advance the simulation by @n@ physics steps, then record one trail
--   point per body. A no-op while paused, so physics and trails freeze.
advanceSim :: Int -> SimState -> SimState
advanceSim n s
  | simPaused s = s
  | otherwise   =
      let world'  = iterate (step (simSoftening s) (simG s) (simDt s))
                            (simWorld s) !! n
          trails' = zipWith push (map bodyPos (bodies world')) (simTrails s)
      in s { simWorld = world', simTrails = trails' }

-- | Flip the paused flag.
togglePause :: SimState -> SimState
togglePause s = s { simPaused = not (simPaused s) }
```

- [ ] **Step 5: Run tests to verify they pass**

Run: `cabal test`
Expected: PASS (6 new Sim examples).

- [ ] **Step 6: Commit**

```bash
git add orbital-sim.cabal src/Orbital/Sim.hs test/Spec.hs
git commit -m "feat: add Sim state with trails and pause toggle"
```

---

## Task 6: Extend Render (trails, sized/coloured bodies, legend)

**Files:**
- Modify: `src/Orbital/Render.hs`
- Modify: `test/Spec.hs`

- [ ] **Step 1: Write the failing test**

In `test/Spec.hs`, the `Render.toScreen` describe block already imports
`toScreen` via `import Orbital.Render (toScreen)`. Change that import to also
bring in `formatSpeed`:

```haskell
import Orbital.Render (toScreen, formatSpeed)
```

Add to the existing `describe "Render.toScreen"` block (or a new block):

```haskell
  describe "Render.formatSpeed" $ do
    it "formats m/s as km/s with one decimal" $
      formatSpeed 29780 `shouldBe` "29.8 km/s"
    it "formats zero" $
      formatSpeed 0 `shouldBe` "0.0 km/s"
```

- [ ] **Step 2: Run test to verify it fails**

Run: `cabal test`
Expected: compile failure — `Orbital.Render` does not export `formatSpeed`.

- [ ] **Step 3: Rewrite Render**

Replace `src/Orbital/Render.hs` with:

```haskell
-- | Turning a 'SimState' into a gloss 'Picture'. This is the ONLY module
--   that depends on gloss for colour — our gloss-free 'Colour' is converted
--   to a gloss 'Color' here via 'toGloss'.
module Orbital.Render
  ( renderSim
  , toScreen
  , formatSpeed
  , windowSize
  ) where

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
toScreen :: Double -> Vec2 -> (Float, Float)
toScreen metresPerPixel (Vec2 x y) =
  ( realToFrac (x / metresPerPixel)
  , realToFrac (y / metresPerPixel) )

-- | Format a speed in m/s as km/s with one decimal, e.g. 29780 -> "29.8 km/s".
formatSpeed :: Double -> String
formatSpeed mps = printf "%.1f km/s" (mps / 1000)

-- | Convert our gloss-free 'Colour' to a gloss 'Color' (fully opaque).
toGloss :: Colour -> Color
toGloss (Colour r g b) = makeColor r g b 1

-- | Render the whole scene back-to-front: trails, then bodies, then legend.
renderSim :: SimState -> Picture
renderSim s = pictures [trailsPic, bodiesPic, legendPic]
  where
    vscale = simViewScale s
    bs     = bodies (simWorld s)
    styles = simStyles s
    trails = simTrails s

    -- Trails: a line through each body's past positions, in its colour.
    trailsPic = pictures
      [ color (toGloss (styleColour st))
              (line (map (toScreen vscale) (trailPoints tr)))
      | (st, tr) <- zip styles trails ]

    -- Bodies: a filled disc of the body's radius and colour.
    bodiesPic = pictures
      [ let (px, py) = toScreen vscale (bodyPos b)
        in translate px py
                     (color (toGloss (styleColour st)) (circleSolid (styleRadius st)))
      | (b, st) <- zip bs styles ]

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
      | (i, (b, st)) <- zip [0 :: Int ..] (zip bs styles) ]

    legendRow b st = pictures
      [ color (toGloss (styleColour st)) (translate 0 4 (circleSolid 5))   -- swatch
      , translate 14 0
          (color white (label (bodyName b ++ "  " ++ formatSpeed (magnitude (bodyVel b))))) ]

    footer =
      let n      = length bs
          rowY i = negate (rowGap * fromIntegral (n + i))
      in  [ translate 0 (rowY 0) (color (greyN 0.7) (label "space to pause")) ]
          ++ [ translate 0 (rowY 1) (color red (label "PAUSED")) | simPaused s ]
```

- [ ] **Step 4: Run test to verify it passes**

Run: `cabal test`
Expected: PASS — `formatSpeed` examples pass; `toScreen` tests still pass.

- [ ] **Step 5: Commit**

```bash
git add src/Orbital/Render.hs test/Spec.hs
git commit -m "feat: render trails, sized/coloured bodies, and a live legend"
```

---

## Task 7: Switch Main to `play` with a pause handler

**Files:**
- Modify: `app/Main.hs`

This task makes the executable compile again and adds the spacebar toggle.
Verified by building and running (the graphical window needs a display).

- [ ] **Step 1: Rewrite Main**

Replace `app/Main.hs` with:

```haskell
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
```

- [ ] **Step 2: Build everything**

Run: `cabal build all`
Expected: library, test-suite, and `exe:orbital-sim` all build with no
warnings or errors.

- [ ] **Step 3: Verify the error path (headless-safe)**

Run: `cabal run -v0 exe:orbital-sim -- does-not-exist.yaml; echo "exit: $?"`
Expected: prints `Failed to load scenario 'does-not-exist.yaml':` with an
error, and `exit: 1`.

- [ ] **Step 4: Run the app (needs a display — manual)**

Run: `cabal run exe:orbital-sim`
Expected: the window opens; planets orbit with coloured trails; a legend
sits top-right showing each body's name and speed plus a "space to pause"
hint; pressing space freezes/resumes the simulation and shows/hides
"PAUSED". Close the window to exit.

- [ ] **Step 5: Commit**

```bash
git add app/Main.hs
git commit -m "feat: switch to gloss play with spacebar pause toggle"
```

---

## Task 8: Example scenarios

**Files:**
- Modify: `scenarios/solar-system.yaml`
- Create: `scenarios/pluto-charon.yaml`
- Create: `scenarios/jupiter-moons.yaml`
- Create: `scenarios/figure-eight.yaml`
- Modify: `test/Spec.hs`

- [ ] **Step 1: Write a failing test that loads every scenario file**

Add to the imports of `test/Spec.hs`:

```haskell
import Orbital.Scenario (loadScenario)
```

(If `loadScenario` is already imported via a different line, ensure it is in
scope — add it to that import list instead of duplicating.)

Add this describe block inside `main = hspec $ do`:

```haskell
  describe "Example scenarios load" $ do
    let scenarios =
          [ "scenarios/solar-system.yaml"
          , "scenarios/pluto-charon.yaml"
          , "scenarios/jupiter-moons.yaml"
          , "scenarios/figure-eight.yaml" ]
    mapM_ (\path ->
      it ("decodes " ++ path) $ do
        result <- loadScenario path
        case result of
          Left err -> expectationFailure (show err)
          Right sc -> length (scenarioSpecs sc) `shouldSatisfy` (> 0))
      scenarios
```

- [ ] **Step 2: Run test to verify it fails**

Run: `cabal test`
Expected: FAIL — the three new files don't exist yet (decode errors /
file-not-found for `pluto-charon`, `jupiter-moons`, `figure-eight`).

- [ ] **Step 3: Update `scenarios/solar-system.yaml`**

Replace `scenarios/solar-system.yaml` with:

```yaml
# Our inner solar system. Default view scale (1e9 m/px), no softening.
gravity: 6.674e-11
timestep: 3600          # 1 hour per step
bodies:
  - name: Sun
    mass: 1.989e30
    position: [0.0, 0.0]
    velocity: [0.0, 0.0]
    colour: star-g
    radius: 14
  - name: Mercury
    mass: 3.285e23
    position: [5.79e10, 0.0]
    velocity: [0.0, 47360.0]
    colour: grey
    radius: 3
  - name: Venus
    mass: 4.867e24
    position: [1.082e11, 0.0]
    velocity: [0.0, 35020.0]
    colour: yellow
    radius: 5
  - name: Earth
    mass: 5.972e24
    position: [1.496e11, 0.0]
    velocity: [0.0, 29780.0]
    colour: blue
    radius: 5
  - name: Mars
    mass: 6.417e23
    position: [2.279e11, 0.0]
    velocity: [0.0, 24070.0]
    colour: red
    radius: 4
```

- [ ] **Step 4: Create `scenarios/pluto-charon.yaml`**

```yaml
# The Pluto–Charon binary. Both orbit a barycentre that lies OUTSIDE Pluto,
# so they visibly circle a common empty point. Positions/velocities are set
# about that barycentre (at the origin) and momenta are balanced.
gravity: 6.674e-11
timestep: 200
metresPerPixel: 7.0e4
bodies:
  - name: Pluto
    mass: 1.303e22
    position: [-2.126e6, 0.0]
    velocity: [0.0, -24.2]
    colour: grey
    radius: 8
  - name: Charon
    mass: 1.586e21
    position: [1.747e7, 0.0]
    velocity: [0.0, 198.9]
    colour: white
    radius: 5
```

- [ ] **Step 5: Create `scenarios/jupiter-moons.yaml`**

```yaml
# Jupiter and its four Galilean moons. Jupiter is so much heavier that we
# leave it at rest (its barycentre wobble is negligible at this scale).
gravity: 6.674e-11
timestep: 100
metresPerPixel: 6.0e6
bodies:
  - name: Jupiter
    mass: 1.898e27
    position: [0.0, 0.0]
    velocity: [0.0, 0.0]
    colour: orange
    radius: 14
  - name: Io
    mass: 8.93e22
    position: [4.217e8, 0.0]
    velocity: [0.0, 17330.0]
    colour: yellow
    radius: 4
  - name: Europa
    mass: 4.8e22
    position: [6.711e8, 0.0]
    velocity: [0.0, 13740.0]
    colour: white
    radius: 4
  - name: Ganymede
    mass: 1.4819e23
    position: [1.0704e9, 0.0]
    velocity: [0.0, 10880.0]
    colour: grey
    radius: 5
  - name: Callisto
    mass: 1.0759e23
    position: [1.8827e9, 0.0]
    velocity: [0.0, 8200.0]
    colour: brown
    radius: 5
```

- [ ] **Step 6: Create `scenarios/figure-eight.yaml`**

```yaml
# The stable three-body figure-eight choreography (Chenciner & Montgomery).
# Dimensionless units: G = 1, three equal unit masses. Softening MUST be 0 —
# the bodies and distances are order 1, so any appreciable softening would
# suppress gravity entirely.
gravity: 1.0
timestep: 0.001
metresPerPixel: 0.004
softening: 0.0
bodies:
  - name: A
    mass: 1.0
    position: [-0.97000436, 0.24308753]
    velocity: [0.46620368, 0.43236573]
    colour: cyan
    radius: 6
  - name: B
    mass: 1.0
    position: [0.97000436, -0.24308753]
    velocity: [0.46620368, 0.43236573]
    colour: magenta
    radius: 6
  - name: C
    mass: 1.0
    position: [0.0, 0.0]
    velocity: [-0.93240737, -0.86473146]
    colour: yellow
    radius: 6
```

- [ ] **Step 7: Run test to verify it passes**

Run: `cabal test`
Expected: PASS — all four scenarios decode and have at least one body.

- [ ] **Step 8: Spot-check each scenario visually (needs a display — manual)**

Run each and confirm it animates sensibly (orbits/trails, legend, pause):

```bash
cabal run exe:orbital-sim -- scenarios/pluto-charon.yaml
cabal run exe:orbital-sim -- scenarios/jupiter-moons.yaml
cabal run exe:orbital-sim -- scenarios/figure-eight.yaml
```

Expected: Pluto–Charon circle a common point; Jupiter's moons orbit at
different speeds; the figure-eight traces its characteristic looping path.

- [ ] **Step 9: Commit**

```bash
git add scenarios/ test/Spec.hs
git commit -m "feat: add example scenarios (solar system, pluto-charon, jupiter moons, figure-eight)"
```

---

## Task 9: Update README and final check

**Files:**
- Modify: `README.md`

- [ ] **Step 1: Update the README**

Replace `README.md` with:

```markdown
# orbital-sim

A small N-body orbital mechanics simulator written in Haskell as a learning
project. It loads initial conditions from a YAML file, integrates Newtonian
gravity with a Velocity Verlet integrator, and animates the result — with
coloured bodies, orbit trails, a live legend, and a pause toggle — in a
window using `gloss`.

## Design

Pure core, effectful shell:

- `Orbital.Vec2` — 2D vector math
- `Orbital.Body` — `Body` and `World` domain types
- `Orbital.Physics` — gravity + Velocity Verlet integrator (softening is a
  parameter)
- `Orbital.Style` — gloss-free display attributes (colour, radius)
- `Orbital.Trail` — bounded per-body position history
- `Orbital.Sim` — the animated `SimState`: world + trails + styles + config
- `Orbital.Scenario` — YAML decoding via aeson's `FromJSON`
- `Orbital.Render` — `SimState -> gloss Picture` (only module touching gloss
  colour)
- `app/Main.hs` — the only `IO`: args, file load, gloss `play` loop

## Controls

- **Space** — pause / resume.

## Build & run

```bash
cabal build all
cabal run exe:orbital-sim                                 # solar system (default)
cabal run exe:orbital-sim -- scenarios/figure-eight.yaml  # a specific scenario
cabal test                                                # unit + property tests
```

## Example scenarios (`scenarios/`)

- `solar-system.yaml` — the Sun and inner planets
- `pluto-charon.yaml` — a true binary orbiting a shared barycentre
- `jupiter-moons.yaml` — Jupiter and the four Galilean moons
- `figure-eight.yaml` — the stable three-body figure-eight choreography

## Scenario format

```yaml
gravity: 6.674e-11     # gravitational constant
timestep: 3600         # fixed physics step, seconds
metresPerPixel: 1.0e9  # optional view scale (default 1e9)
softening: 0.0         # optional softening length, metres (default 0)
bodies:
  - name: Earth
    mass: 5.972e24
    position: [1.496e11, 0.0]   # metres
    velocity: [0.0, 29780.0]    # metres/second
    colour: blue                # optional named colour (default white)
    radius: 5                   # optional display radius, px (default 4)
```

Named colours: stellar classes `star-o`..`star-m`, plus `red`, `orange`,
`yellow`, `green`, `cyan`, `blue`, `violet`, `magenta`, `grey`, `brown`,
`white`. An unknown name is a load error.
```

- [ ] **Step 2: Final full check**

Run: `cabal build all && cabal test`
Expected: everything builds and all tests pass.

- [ ] **Step 3: Commit**

```bash
git add README.md
git commit -m "docs: document visuals, controls, and example scenarios"
```

---

## Self-Review Notes

- **Spec coverage:** colour palette (T1), trails (T2), softening parameter
  (T3), colour/radius/view-scale/softening YAML parsing incl. unknown-colour
  error and defaults (T4), `SimState`/trails/pause incl. index-alignment and
  paused no-op (T5), trails+sized+coloured rendering+legend+`formatSpeed`
  (T6), `play` + spacebar handler + "space to pause"/"PAUSED" (T6 render,
  T7 wiring), four example scenarios (T8), docs (T9). All spec sections
  mapped.
- **Type consistency:** `accelerations :: Double -> Double -> [Body] ->
  [Vec2]` and `step :: Double -> Double -> Double -> World -> World` (eps, g,
  dt) used consistently in T3, T5; `Scenario` fields (`scenarioG`,
  `scenarioDt`, `scenarioViewScale`, `scenarioSoftening`, `scenarioSpecs`)
  and `BodySpec`/`specBody`/`specStyle` consistent across T4, T5, T8;
  `SimState` accessors and `trailLength` consistent across T5, T6; `renderSim
  :: SimState -> Picture`, `windowSize`, `formatSpeed` consistent across T6,
  T7.
- **Executable build:** intentionally deferred to T7 (the TDD loop uses
  `cabal test`, which does not build the exe); flagged at the top and in T4.
```
