# Orbital Sim — Keyboard Zoom Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Add runtime keyboard zoom (in/out/reset) to the simulator by making the view scale a live, clamped value on `SimState`.

**Architecture:** `SimState` keeps the scenario's original scale in a new `simBaseScale` field; pure `zoomBy`/`resetZoom` operate on `simViewScale` (clamped relative to the base). `Main`'s `play` event handler maps `+`/`=`/`-`/`0` to those operations. The legend hint is extended.

**Tech Stack:** GHC + Cabal, `gloss`, `hspec`.

**Execution note:** The TDD loop is `cabal test` (library + tests). Task 2 changes the executable (`app/Main.hs`) and is verified with `cabal build all` + a manual window check.

---

## Task 1: Zoom operations on Sim

**Files:**
- Modify: `src/Orbital/Sim.hs`
- Modify: `test/Spec.hs`

- [ ] **Step 1: Write the failing tests**

In `test/Spec.hs`, inside the existing `describe "Sim"` block (which already
defines `scn` via `initSim`), add these examples at the end of the block:

```haskell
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
```

(Note: `scenarioViewScale` is already in scope via `import Orbital.Scenario`.)

- [ ] **Step 2: Run tests to verify they fail**

Run: `cabal test`
Expected: compile failure — `zoomBy`, `resetZoom`, `simBaseScale` not in scope.

- [ ] **Step 3: Add the field, exports, and operations to Sim**

In `src/Orbital/Sim.hs`, extend the module export list to include the new
functions:

```haskell
module Orbital.Sim
  ( SimState(..)
  , trailLength
  , initSim
  , advanceSim
  , togglePause
  , zoomBy
  , resetZoom
  ) where
```

Add the `simBaseScale` field to `SimState` (immediately after
`simViewScale`):

```haskell
  , simViewScale :: !Double     -- metres per pixel (live; changed by zoom)
  , simBaseScale :: !Double     -- the scenario's original metresPerPixel (for reset)
```

In `initSim`, set the new field alongside `simViewScale`:

```haskell
  , simViewScale = scenarioViewScale sc
  , simBaseScale = scenarioViewScale sc
```

Add the two operations at the end of the file:

```haskell
-- | Multiply the live view scale by @factor@, clamped to
--   [base/1000, base*1000]. Zooming *in* uses a factor < 1 (fewer metres per
--   pixel); zooming out uses a factor > 1. Clamping relative to the base
--   scale keeps the limits sensible whatever the scenario's scale.
zoomBy :: Double -> SimState -> SimState
zoomBy factor s =
  let lo     = simBaseScale s / 1000
      hi     = simBaseScale s * 1000
      scaled = simViewScale s * factor
  in s { simViewScale = max lo (min hi scaled) }

-- | Restore the scenario's original view scale.
resetZoom :: SimState -> SimState
resetZoom s = s { simViewScale = simBaseScale s }
```

- [ ] **Step 4: Run tests to verify they pass**

Run: `cabal test`
Expected: PASS (5 new Sim examples).

- [ ] **Step 5: Commit**

```bash
git add src/Orbital/Sim.hs test/Spec.hs
git commit -m "feat: add clamped zoomBy/resetZoom operations to Sim"
```

---

## Task 2: Wire zoom keys in Main and update the legend hint

**Files:**
- Modify: `app/Main.hs`
- Modify: `src/Orbital/Render.hs`

- [ ] **Step 1: Extend the Main event handler**

In `app/Main.hs`, widen the gloss import to bring in the `Char` key
constructor — change the `Graphics.Gloss.Interface.Pure.Game` import to:

```haskell
import Graphics.Gloss.Interface.Pure.Game
  ( play, Event(EventKey), Key(SpecialKey, Char), SpecialKey(KeySpace)
  , KeyState(Down) )
```

Add `zoomBy` and `resetZoom` to the `Orbital.Sim` import:

```haskell
import Orbital.Sim (SimState, initSim, advanceSim, togglePause, zoomBy, resetZoom)
```

Replace the `handleEvent` definition with:

```haskell
-- | Spacebar toggles pause; +/- zoom; 0 resets zoom; other events ignored.
handleEvent :: Event -> SimState -> SimState
handleEvent (EventKey (SpecialKey KeySpace) Down _ _) = togglePause
handleEvent (EventKey (Char '+') Down _ _)            = zoomBy 0.8   -- zoom in
handleEvent (EventKey (Char '=') Down _ _)            = zoomBy 0.8   -- (+ without Shift)
handleEvent (EventKey (Char '-') Down _ _)            = zoomBy 1.25  -- zoom out
handleEvent (EventKey (Char '0') Down _ _)            = resetZoom
handleEvent _                                         = id
```

- [ ] **Step 2: Update the legend hint**

In `src/Orbital/Render.hs`, the `footer` currently shows the label
`"space to pause"`. Change that label string to include the zoom controls:

```haskell
      in  [ translate 0 (rowY 0) (color (greyN 0.7) (label "space pause  -  +/- zoom  -  0 reset")) ]
```

(Using `-` separators rather than `·` keeps it within gloss's basic vector
font glyphs.)

- [ ] **Step 3: Build everything**

Run: `cabal build all`
Expected: library, tests, and `exe:orbital-sim` build with no warnings.

- [ ] **Step 4: Manual window check (needs a display)**

Run: `cabal run exe:orbital-sim`
Expected: `+`/`=` zooms in, `-` zooms out, `0` resets; the legend hint reads
`space pause  -  +/- zoom  -  0 reset`.

Also run with the Moon present to confirm zoom resolves it:

Run: `cabal run exe:orbital-sim -- scenarios/solar-system.yaml`
Expected: zooming in far enough separates the Moon from Earth.

- [ ] **Step 5: Commit**

```bash
git add app/Main.hs src/Orbital/Render.hs
git commit -m "feat: wire +/-/0 zoom keys and update legend hint"
```

---

## Task 3: Update README and final check

**Files:**
- Modify: `README.md`

- [ ] **Step 1: Update the Controls section**

In `README.md`, replace the `## Controls` section with:

```markdown
## Controls

- **Space** — pause / resume.
- **`+` / `-`** — zoom in / out.
- **`0`** — reset zoom to the scenario's default.
```

- [ ] **Step 2: Final full check**

Run: `cabal build all && cabal test`
Expected: everything builds and all tests pass.

- [ ] **Step 3: Commit**

```bash
git add README.md
git commit -m "docs: document zoom controls"
```

---

## Self-Review Notes

- **Spec coverage:** `simBaseScale` field + `zoomBy` clamp + `resetZoom`
  (T1), `+`/`=`/`-`/`0` key wiring + legend hint (T2), docs (T3). All spec
  sections mapped.
- **Type consistency:** `zoomBy :: Double -> SimState -> SimState`,
  `resetZoom :: SimState -> SimState`, `simBaseScale`/`simViewScale`
  accessors used consistently in T1 (Sim + tests) and T2 (Main). `initSim`
  sets both scale fields.
- **No new SimState constructors:** only `initSim` builds a `SimState` by
  record literal, so adding `simBaseScale` requires no other construction-site
  changes; the `Sim` tests use `initSim`, not a raw record.
- **Executable build:** `app/Main.hs` change verified via `cabal build all`
  in T2 (the `cabal test` loop does not build the exe).
```
