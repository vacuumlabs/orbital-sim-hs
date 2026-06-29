# orbital-sim — Keyboard Zoom Design

**Date:** 2026-06-19
**Status:** Approved (design phase)
**Builds on:** [2026-06-18-orbital-sim-visuals-design.md](2026-06-18-orbital-sim-visuals-design.md)

## Purpose

Let the viewer zoom the view in and out at runtime via the keyboard, instead
of the view scale being fixed at load time from the scenario's
`metresPerPixel`. Resolves cases like the Moon sitting < 1 px from Earth at
the default scale — zoom in to separate them.

## Approach

The view scale (`simViewScale`, metres per pixel) becomes a *live* value the
event handler can change. Zoom is multiplicative and about the screen centre
(the origin); there is no panning. The guiding principle is unchanged: the
zoom operations are pure functions on `SimState`; only `Main` turns key
events into calls.

## State (`Sim.hs`)

`SimState` gains one field:

```haskell
  , simBaseScale :: !Double   -- the scenario's original metresPerPixel (for reset)
```

`simViewScale` remains the live scale used by `Render`. `initSim` sets both
`simViewScale` and `simBaseScale` to `scenarioViewScale sc`.

## Pure operations (`Sim.hs`)

```haskell
-- Multiply the live view scale by a factor, clamped relative to the base
-- scale so you cannot zoom into numerical oblivion or out past all sense.
zoomBy :: Double -> SimState -> SimState

-- Restore the scenario's original scale.
resetZoom :: SimState -> SimState
```

- Clamp range: `[simBaseScale / 1000, simBaseScale * 1000]`. Clamping
  relative to the base keeps the limits sensible across scenarios at wildly
  different scales.
- Zoom factors: in = ×0.8, out = ×1.25 (reciprocals, so an in/out pair
  returns to the same scale). Zooming *in* means *fewer* metres per pixel,
  hence a factor < 1.

## Controls (`Main.hs`)

Extend `handleEvent`:

- `+` / `=` → `zoomBy 0.8` (zoom in; `=` because `+` normally needs Shift)
- `-`       → `zoomBy 1.25` (zoom out)
- `0`       → `resetZoom`

These are `EventKey (Char c) Down _ _` cases alongside the existing spacebar
case.

## Legend (`Render.hs`)

The hint line is extended to:

```
space pause · +/- zoom · 0 reset
```

## Testing (`test/Spec.hs`)

Unit tests on the pure `Sim` operations:

- `zoomBy 0.8` reduces `simViewScale`; `zoomBy 1.25` increases it.
- `zoomBy` clamps at the lower bound (`simBaseScale / 1000`) and the upper
  bound (`simBaseScale * 1000`) for extreme repeated zooming.
- `zoomBy 0.8` then `zoomBy 1.25` round-trips to the original scale.
- `resetZoom` restores `simViewScale` to `simBaseScale` after zooming.

Key-wiring and the rendered legend remain manual checks (need a display).
