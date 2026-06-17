# orbital-sim — Design

**Date:** 2026-06-17
**Status:** Approved (design phase)

## Purpose

A small, readable Haskell application that simulates the gravitational
motion of celestial bodies and renders their orbits in a graphical window.
The primary goal is **learning**: the codebase should be idiomatic and
representative of Haskell "in the wild," so that reading through it builds
familiarity with real-world Haskell patterns (pure core / effectful shell,
typeclass-driven decoding, property-based testing, Cabal tooling).

## Guiding Principle

**Pure core, effectful shell.** The physics and domain model know nothing
about `gloss`, YAML, or `IO`. Side effects (reading the config file,
opening the window) live only at the boundary in `Main`. The simulation
step is a pure function `World -> World`.

Module dependencies point only *inward*, so the code can be read bottom-up
(`Vec2` → `Body` → `Physics`) and each module understood fully before
moving up the stack.

## Project Layout

```
orbital-sim/
├── orbital-sim.cabal        # Cabal project + dependency list
├── app/
│   └── Main.hs              # IO shell: parse args, load YAML, launch gloss
├── src/
│   └── Orbital/
│       ├── Vec2.hs          # 2D vector type + math (pure)
│       ├── Body.hs          # Body & World types (pure)
│       ├── Physics.hs       # gravity + Velocity Verlet integrator (pure)
│       ├── Scenario.hs      # YAML config types + FromJSON instances
│       └── Render.hs        # World -> gloss Picture
├── scenarios/
│   └── solar-system.yaml    # example initial conditions
└── test/
    └── Spec.hs             # hspec + QuickCheck
```

## Tooling & Dependencies

- **Build tool:** Cabal (modern default).
- **Graphics:** `gloss` — its `simulate` function owns the render loop and
  takes pure step/render functions.
- **Config:** `yaml` (the aeson-based package), which reuses aeson's
  `FromJSON` typeclass for decoding. YAML decodes into the same aeson
  `Value` representation as JSON, so we write `FromJSON` instances once.
- **Testing:** `hspec` (example-based) + `QuickCheck` (property-based).

## Core Types

```haskell
-- Vec2.hs
data Vec2 = Vec2 { vx :: Double, vy :: Double }
-- helpers: (.+.), (.-.), (.*) scaling, dot, magnitude, etc.

-- Body.hs
data Body = Body
  { bodyName :: String
  , bodyMass :: Double
  , bodyPos  :: Vec2
  , bodyVel  :: Vec2
  }

newtype World = World { bodies :: [Body] }
```

All types are small, immutable records. A simulation step computes a whole
new `World` from the old one.

## Data Flow

```
YAML file ──decode──▶ Scenario ──build──▶ World ──┐
                                                  │
                            gloss simulate loop:  │
                          ┌───────────────────────┘
                          ▼
          World ──Physics.step dt──▶ World   (called repeatedly)
            │
            └──Render.draw──▶ Picture ──▶ window
```

`gloss.simulate` is handed three pure things: the initial `World`, a
`World -> Picture` render function, and a step function. `Main` performs
`IO` only to read the file and launch the window.

**Fixed timestep:** gloss passes a *variable* timestep to the step
function, but a stable physics sim wants a *fixed* `dt`. We use a fixed
internal `dt` (a common real-world pattern) and comment on why.

## Physics (`Physics.hs`) — annotated centrepiece

**Gravitational acceleration.** For each body, sum the pull from every
other body via Newton's law `F = G·m₁·m₂ / r²`, converted to acceleration
(`a = F/m`; the body's own mass cancels). A softening term `ε` in the
denominator (`r² + ε²`) avoids numerical blow-ups when bodies are very
close. Commented.

**Velocity Verlet step** (documented heart of the project):

```haskell
-- One step of Velocity Verlet. Given accelerations a(t):
--   1. x(t+dt) = x(t) + v(t)·dt + ½·a(t)·dt²
--   2. compute a(t+dt) from the NEW positions
--   3. v(t+dt) = v(t) + ½·(a(t) + a(t+dt))·dt
-- Averaging old & new acceleration (step 3) is what makes Verlet
-- conserve energy far better than Euler — orbits stay closed
-- instead of spiralling out.
step :: Double -> World -> World
```

Key subtlety to comment on: accelerations depend on *all* positions, so we
compute all new positions first, then recompute accelerations, then update
all velocities — it cannot be done body-by-body. Immutable data makes this
clearer (build a new `World` from the old).

## Scenario Loading (`Scenario.hs`) & Error Handling

Example `scenarios/solar-system.yaml`:

```yaml
# G in these units; dt is the fixed physics timestep
gravity: 6.674e-11
timestep: 3600        # seconds per step
bodies:
  - name: Sun
    mass: 1.989e30
    position: [0.0, 0.0]
    velocity: [0.0, 0.0]
  - name: Earth
    mass: 5.972e24
    position: [1.496e11, 0.0]
    velocity: [0.0, 29780.0]
```

Types with `FromJSON` instances in idiomatic applicative style:

```haskell
data Scenario = Scenario
  { scenarioG      :: Double
  , scenarioDt     :: Double
  , scenarioBodies :: [Body]
  }

instance FromJSON Body where
  parseJSON = withObject "Body" $ \o -> Body
    <$> o .: "name"
    <*> o .: "mass"
    <*> o .: "position"   -- decoded into Vec2
    <*> o .: "velocity"
```

**Error handling:** `decodeFileEither` returns
`Either ParseException Scenario`. `Main` pattern-matches: on `Left`, print
a friendly message and exit non-zero; on `Right`, launch the sim. This
demonstrates "errors as values via `Either`, handled at the boundary"
rather than exceptions. A hardcoded fallback scenario path lets it run
with no args.

## Testing (`test/Spec.hs`)

Run via `cabal test`. Two flavours:

**Unit tests (`hspec`)** — example-based checks on pure functions:

```haskell
describe "Vec2" $ do
  it "adds componentwise" $
    Vec2 1 2 .+. Vec2 3 4 `shouldBe` Vec2 4 6
  it "magnitude of (3,4) is 5" $
    magnitude (Vec2 3 4) `shouldBe` 5
```

**Property tests (`QuickCheck`)** — physical invariants over random worlds:

```haskell
-- Total momentum (Σ mᵢ·vᵢ) is conserved across a Verlet step,
-- because gravitational forces are equal-and-opposite (Newton's 3rd law).
prop_momentumConserved :: World -> Property
prop_momentumConserved w =
  totalMomentum (step dt w) ~== totalMomentum w
```

Requires an `Arbitrary World` instance and an approximate-equality
operator `~==` (floating-point math is never exact — itself a teaching
point). Commented on *why* momentum is conserved exactly but energy only
approximately (Verlet bounds energy drift rather than eliminating it), so
momentum is tested strictly and energy loosely.

This pairing — examples for clarity, properties for invariants — mirrors
how good Haskell test suites are written.
