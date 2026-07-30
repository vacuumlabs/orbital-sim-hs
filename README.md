# orbital-sim

A small N-body orbital mechanics simulator written in Haskell as a learning
project. It loads initial conditions from a YAML file, integrates Newtonian
gravity with a Velocity Verlet integrator, merges bodies that collide, and
animates the result — with coloured bodies, orbit trails, a live legend, and
a pause toggle — in a window using `gloss`.

## Design

Pure core, effectful shell:

- `Orbital.Vec2` — 2D vector math
- `Orbital.Body` — `Body` and `World` domain types
- `Orbital.Physics` — gravity + Velocity Verlet integrator (softening is a
  parameter)
- `Orbital.Collision` — perfectly inelastic merging of touching bodies,
  resolved over whole connected clusters
- `Orbital.Style` — gloss-free display attributes (colour, radius)
- `Orbital.Trail` — bounded per-body position history, including the fading
  "ghost" trails left behind by bodies that have merged away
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
- `collision.yaml` — a head-on merge, with a third body passing by untouched
- `five-way-collision.yaml` — five bodies fusing into one in a single step
- `chaos-20.yaml` — twenty jittered bodies cascading into a few survivors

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
    bodyRadius: 6.371e6         # optional physical radius, m (default from mass)
    radius: 5                   # optional display radius, px (default 4)
```

`bodyRadius` is physical (metres) and drives collision detection; it defaults
to a density-derived estimate from the mass. `radius` is the drawn size in
pixels. Keep the two in step — `radius ≈ bodyRadius / metresPerPixel` — so
bodies merge exactly when their discs visibly touch. That only holds at the
scenario's own `metresPerPixel`, though: zooming changes how many metres a pixel
covers but not the drawn size of a disc, so once you zoom the discs stop
touching at exactly the moment the bodies merge.

Named colours: stellar classes `star-o`..`star-m`, plus `red`, `orange`,
`yellow`, `green`, `cyan`, `blue`, `violet`, `magenta`, `grey`, `brown`,
`white`. An unknown name is a load error.
