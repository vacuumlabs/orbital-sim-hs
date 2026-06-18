# orbital-sim — Visuals & Player Enhancements Design

**Date:** 2026-06-18
**Status:** Approved (design phase)
**Builds on:** [2026-06-17-orbital-sim-design.md](2026-06-17-orbital-sim-design.md)

## Purpose

Enhance the existing orbital simulator with richer visuals and player
features, plus a library of example scenarios. Three goals:

1. **Drawing improvements** — per-body colour and display size from YAML.
2. **Player improvements** — orbital trails, an on-screen legend with live
   speed, and a spacebar pause/resume toggle.
3. **Example configurations** — a set of ready-to-run scenarios.

The guiding principle is unchanged: **physics stays pure; graphics stay
confined to `Render`.** New display concerns live in new, focused modules
rather than polluting the physics core. All new code follows the existing
comment-heavy style, and the key invariants are documented inline.

## Module Layout

```
src/Orbital/
├── Vec2.hs        (unchanged)
├── Body.hs        (unchanged — stays physics-only)
├── Physics.hs     (extended — softening becomes a parameter)
├── Style.hs       NEW — display attributes (colour, radius), gloss-free
├── Trail.hs       NEW — bounded position history (pure)
├── Sim.hs         NEW — animated model: world + trails + styles + config
├── Scenario.hs    (extended — parse colour/radius/view scale, build a Sim)
└── Render.hs      (extended — sizes, colours, trails, legend)
app/Main.hs        (extended — animate SimState instead of World)
```

Two architectural decisions:

- **`Style` is gloss-free.** It holds our own `data Colour = Colour Float
  Float Float` and a `styleRadius`. `Render` is the *only* module that
  converts our `Colour` into a gloss `Color`. The config/data layers carry
  no graphics dependency.
- **The animated model becomes `SimState`, not `World`.** Trails need
  history. `simTrails` and `simStyles` are index-aligned with
  `bodies simWorld`. This is safe because `Physics.step` never adds,
  removes, or reorders bodies — an invariant documented in `Sim.hs`.

## Physics Change: Softening Becomes a Parameter

The original `Physics` module hardcoded `softening = 1.0e7` metres. A single
absolute softening length cannot serve scenarios at wildly different scales
(SI-scale solar systems vs. the dimensionless figure-eight where `G = 1` and
positions are ~1 unit — there `1e7` would zero out gravity entirely). So
softening becomes a **parameter**:

```haskell
accelerations :: Double -> Double -> [Body] -> [Vec2]   -- (softening, G, bodies)
step          :: Double -> Double -> Double -> World -> World  -- (softening, G, dt, world)
```

It is plumbed from the scenario (`scenarioSoftening`, default **0**) through
`SimState` (`simSoftening`) into each `step` call. With `ε = 0` the physics
is exact Newtonian gravity, which is correct for all the (stable,
non-colliding) scenarios here; a future chaotic scenario can opt into a
non-zero value for numerical safety. Momentum is still conserved for any
softening (forces remain pairwise equal-and-opposite), so the existing
property test holds — it just passes an explicit softening argument.

## Colour Palette (`Style.hs`)

Defined as `Colour` values with `colourByName :: String -> Maybe Colour`.
Omitted colour defaults to **white**; an unrecognised name is a decode
**error** (`fail "unknown colour: ..."`), never a silent fallback.

**Stellar (Morgan–Keenan spectral classes), hot → cool — representative
true colours:**

| Name | Class | Colour |
|------|-------|--------|
| `star-o` | O | blue |
| `star-b` | B | blue-white |
| `star-a` | A | white |
| `star-f` | F | yellow-white |
| `star-g` | G | yellow (our Sun) |
| `star-k` | K | orange |
| `star-m` | M | red-orange |

**Generic planet colours (11):** `red`, `orange`, `yellow`, `green`,
`cyan`, `blue`, `violet`, `magenta`, `grey`, `brown`, `white`.

A comment in `Style.hs` notes the MK-class source of the stellar colours.

## YAML Schema Changes

Three new optional fields (consistent with the `.:?` / `.!=` pattern):

```yaml
gravity: 6.674e-11
timestep: 3600
metresPerPixel: 1.0e9     # optional view scale; defaults to 1.0e9
softening: 0.0            # optional softening length (m); defaults to 0
bodies:
  - name: Sun
    mass: 1.989e30
    position: [0.0, 0.0]
    velocity: [0.0, 0.0]
    colour: star-g        # optional named colour; defaults to white
    radius: 12            # optional display radius (px); defaults to 4
  - name: Earth
    mass: 5.972e24
    position: [1.496e11, 0.0]
    velocity: [0.0, 29780.0]
    colour: blue
    # radius omitted -> default 4
```

- **`colour`** — named colour (see palette). Omitted → white. Unknown → error.
- **`radius`** — display radius in pixels. Omitted → 4.
- **`metresPerPixel`** — view scale (metres per screen pixel). Omitted → 1.0e9.
- **`softening`** — softening length ε in metres (see Physics Change above).
  Omitted → 0.0.

### Parsing structure

`Scenario.hs` introduces:

```haskell
data BodySpec = BodySpec { specBody :: Body, specStyle :: Style }
```

Its `FromJSON` instance decodes the physics fields into a `Body` and the
display fields into a `Style` from the *same* YAML object — the two
concerns are separated in the types even though they share one YAML node:

```haskell
instance FromJSON BodySpec where
  parseJSON = withObject "Body" $ \o -> do
    body   <- Body <$> o .:  "name"
                   <*> o .:  "mass"
                   <*> o .:  "position"
                   <*> o .:  "velocity"
    cName  <- o .:? "colour"                       -- Maybe String
    colour <- case cName of
                Nothing -> pure defaultColour       -- white
                Just s  -> maybe (fail ("unknown colour: " ++ s))
                                 pure (colourByName s)
    radius <- o .:? "radius" .!= defaultRadius
    pure (BodySpec body (Style colour radius))
```

`Scenario` becomes:

```haskell
data Scenario = Scenario
  { scenarioG         :: Double
  , scenarioDt        :: Double
  , scenarioViewScale :: Double      -- metresPerPixel, default 1.0e9
  , scenarioSoftening :: Double      -- softening, default 0.0
  , scenarioSpecs     :: [BodySpec]
  }
```

with `scenarioViewScale` parsed via `o .:? "metresPerPixel" .!= 1.0e9` and
`scenarioSoftening` via `o .:? "softening" .!= 0.0`.

## Style, Trail & Sim Types

`Style.hs` (gloss-free):

```haskell
data Colour = Colour !Float !Float !Float        -- RGB, each 0..1
data Style  = Style { styleColour :: Colour, styleRadius :: Float }

defaultColour :: Colour          -- white
defaultRadius :: Float           -- 4
colourByName  :: String -> Maybe Colour
```

`Trail.hs` (pure, gloss-free):

```haskell
-- A bounded history of past positions, newest first.
data Trail = Trail { trailMax :: Int, trailPoints :: [Vec2] }

emptyTrail :: Int -> Trail                  -- empty, with the given cap
push       :: Vec2 -> Trail -> Trail        -- prepend, then truncate to trailMax
```

`Sim.hs`:

```haskell
data SimState = SimState
  { simWorld     :: World      -- physics; advanced each frame
  , simTrails    :: [Trail]    -- index-aligned with `bodies simWorld`
  , simStyles    :: [Style]    -- index-aligned; static
  , simG         :: Double
  , simDt        :: Double
  , simViewScale :: Double     -- metres per pixel
  , simSoftening :: Double     -- softening length passed to Physics.step
  , simPaused    :: Bool       -- when True, advanceSim is a no-op
  }

trailLength :: Int             -- hardcoded = 300

initSim     :: Scenario -> SimState        -- starts unpaused
advanceSim  :: Int -> SimState -> SimState -- no-op when simPaused
togglePause :: SimState -> SimState        -- flips simPaused
```

## Data Flow Per Frame

```
gloss simulate loop:
  advanceSim stepsPerFrame:
    1. run Physics.step simSoftening simG simDt N times on simWorld
    2. for each body, push its new position onto its Trail (bounded at 300)
  renderSim:
    SimState -> Picture   (reads simViewScale)
```

`initSim` builds the `SimState` from a `Scenario`: it splits each
`BodySpec` into a `Body` (→ `World`) and a `Style`, seeds each `Trail` with
the body's starting position via `push p (emptyTrail trailLength)`, and
copies `scenarioG`/`scenarioDt`/`scenarioViewScale`/`scenarioSoftening` into
the state.

`advanceSim` runs the existing pure `Physics.step` N times, then prepends
each body's new position onto its trail. Exactly one trail point is
recorded per frame, so 300 points ≈ 5 s of motion at 60 fps. When
`simPaused` is `True`, `advanceSim` returns the state unchanged — physics
and trails both freeze. `togglePause` simply flips `simPaused`.

## Rendering (`Render.hs`)

`renderSim :: SimState -> Picture` (the tested `toScreen` is retained).
The scene is layered back-to-front:

1. **Trails** (underneath) — each body's trail points mapped through
   `toScreen` (using `simViewScale`) and drawn as a gloss `line` in the
   body's colour. Our `Colour` → gloss `Color` conversion happens here via
   `toGloss :: Colour -> Color` (using `makeColor`).
2. **Bodies** — `circleSolid (styleRadius style)`, translated to screen
   position, in the body's colour. Replaces the previous hardcoded white
   radius-4 disc.
3. **Legend** (on top) — fixed in the **top-right**, in screen space. One
   row per body: a small filled colour swatch, the body's name, and its
   current speed from `magnitude (bodyVel b)`, formatted in km/s to one
   decimal via `formatSpeed :: Double -> String`. Rows stack downward.
   Below the body rows: a static **"space to pause"** hint, and when
   `simPaused` is `True` an additional **"PAUSED"** line.

Practical notes (commented in code):

- The window is **800×800** with the origin centred, so the top-right
  corner is `(+400, +400)`. The window size is a single shared constant
  (`windowSize`) used by both `Main` and the legend layout, so they cannot
  drift apart.
- gloss vector `Text` renders very large by default; legend text is
  `scale`d down (≈0.1) with rows spaced to match.

## `Main.hs` Changes

`Main` now loads the scenario, calls `initSim` to build the `SimState`, and
hands the model to gloss's **`play`** (not `simulate`) so it can handle
input. `play` takes the same step (`advanceSim stepsPerFrame`) and render
(`renderSim`) functions plus an event handler:

```haskell
handleEvent :: Event -> SimState -> SimState
handleEvent (EventKey (SpecialKey KeySpace) Down _ _) = togglePause
handleEvent _                                         = id
```

The view scale comes from the scenario (via `SimState`), so the previous
hardcoded `metresPerPixel` constant in `Main` is removed. `stepsPerFrame`
remains a constant. The fixed-`dt` rationale, the switch to `play`, and the
`windowSize` constant are documented.

## Example Scenarios (`scenarios/`)

All use realistic-but-approximate data and the new fields.

1. **`solar-system.yaml`** (updated) — Sun (`star-g`, large radius) plus a
   few planets in distinct planet colours. Keeps existing `gravity`/
   `timestep`; default view scale.
2. **`pluto-charon.yaml`** — the Pluto–Charon binary, which orbits a
   barycentre *outside* Pluto. Tight separation (~17,500 km), so a small
   `metresPerPixel` and a short `timestep` tuned to be watchable.
3. **`jupiter-moons.yaml`** — Jupiter plus the four Galilean moons (Io,
   Europa, Ganymede, Callisto) at approximate orbital radii and speeds.
   View scale ~10⁶ km range.
4. **`figure-eight.yaml`** — the stable three-body figure-eight
   choreography: three equal masses on the famous orbit, using the
   well-known dimensionless initial conditions. Sets `gravity: 1`,
   `softening: 0`, with a tuned `timestep` and view scale; three distinct
   colours, no central body. (Softening *must* be 0 here — the bodies and
   distances are O(1), so any appreciable ε would suppress gravity.)

## Testing (`test/Spec.hs`)

hspec + QuickCheck, testing the pure helpers (gloss `Picture`s are not
asserted on).

**Unit tests:**
- **`Trail`** — `push` prepends newest-first; length never exceeds
  `trailMax`; pushing onto a full trail drops the oldest; `emptyTrail` is
  empty.
- **`Style`** — `colourByName` returns `Just` for a known stellar name and
  a known planet name, `Nothing` for an unknown name; `defaultRadius` value.
- **`Scenario`** — decodes a body *with* `colour`/`radius`; defaults applied
  when both omitted (white, 4); **unknown colour name → decode failure**;
  `metresPerPixel` and `softening` defaults applied when omitted (1.0e9, 0.0).
- **`Sim`** — `initSim` seeds one trail point per body and produces
  trails/styles index-aligned with bodies, starting unpaused; `advanceSim`
  advances positions (world changes) and appends exactly one trail point per
  body per call; trail length caps at `trailLength` after enough calls;
  `togglePause` flips `simPaused`; `advanceSim` on a paused state returns it
  unchanged (world and trails identical).
- **`Render`** — `formatSpeed` formats m/s into km/s with one decimal
  (e.g. `29780 -> "29.8 km/s"`); existing `toScreen` tests retained.

**Property tests:**
- Momentum conservation via `Physics.step` (retained).
- For any sequence of pushes, `length (trailPoints t) <= trailMax t`.
