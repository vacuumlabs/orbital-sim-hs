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
cabal run exe:orbital-sim                       # uses scenarios/solar-system.yaml
cabal run exe:orbital-sim -- path/to/other.yaml # custom scenario
cabal test                                      # unit + property tests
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
