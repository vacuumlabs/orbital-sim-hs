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
- **`+` / `-`** — zoom in / out.
- **`.`** — reset view to the scenario's default.
- **arrow keys** — pan the view.
- **`[` / `]`** — speed up / down.
- **`t`** — toggle trails on / off
- **`tab`** — cycle which body the view centres on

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
- `alpha-centauri.yaml` — the Alpha Centauri A/B binary plus distant Proxima Centauri
- `kepler-16.yaml` — a circumbinary planet orbiting both stars of a close binary
- `16-cygni.yaml` — the full A/B/C triple, with an eccentric (e = 0.69) planet around B
- `tau-ceti.yaml` — a Sun-like star with four disputed/unconfirmed planet candidates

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
