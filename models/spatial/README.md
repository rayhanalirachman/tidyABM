# The spatial corpus: 24 spatial models

The spatial half of [the corpus](../README.md), kept separate from the
[sixty-six non-spatial models](../non-spatial/README.md). Those models live in
attribute space or on an abstract network; these live on a lattice or in
continuous space, and they are what the spatial grammar was built against.

The design probe that produced the grammar is [`design-probe.md`](design-probe.md);
the surface it settled on is [`grammar-spec.md`](grammar-spec.md).

## The idea

Spatial geometry lives in `abm_space()` (`type = "grid"` for 1-D/2-D discrete
lattices, or `type = "continuous"` for 1-D/2-D coordinate boxes), separate from
undirected social connections in `abm_network()`, so a model can combine space
and a network at once (disambiguated via `via = "space"` / `"network"`). On a
grid with patches, patches are ordinary agents so `abm_neighbours()`,
`abm_match(pair = "network")`, and `abm_edges()` work unchanged. Mobile agents
carry `.cell` (and `.x` / `.y`), read their current patch's columns directly as
read-only `cell_<col>`, write back explicitly via `abm_tell(..., to = .cell)`
(including `.resolve = "add"` for `+=`), and move via `abm_move()`.

| tier | adds | unlocks |
|---|---|---|
| **L0** | `abm_space(type = "grid", dims, diagonals, torus, on)`, `.x` / `.y`, count inheritance, `abm_grid()` | every patch-only model (1-D and 2-D) |
| **L1** | `abm_neighbours(..., .where = "west")` | ordered-neighbour lattices (1-D CA) |
| **L2** | `.cell`, `cell_<col>`, `at =` (`"unique"`, formulas), `abm_tell(to = .cell, .resolve = "add")`, scoped `abm_match(.by = .cell, ...)`, `abm_move()` | turtle-≠-patch models |
| **L2+** | `abm_move(direction =, range = <scalar|col>, when =, axes_only =, avoid_occupied =, to = "random_empty" | offset() | forward())`, torus-aware `.dist` (with cell bucketing for `.dist <= r`) | Sugarscape, Langton's Ant, Rebellion, continuous space |

## The models

Each model has a page with the concept, the package code, the numbers and a
figure, and a script that reproduces all three.

| # | model | tier | validated against |
|---|---|---|---|
| 1 | [Conway's Game of Life](sp-01-life.md) | L0 | blinker period 2; glider centroid gains exactly (+1, −1) every 4 ticks; random soup relaxes to 0.0281 by tick 1500 against a published ash density of 0.0287 |
| 2 | [Elementary 1-D CA (rule 90)](sp-02-ca1d.md) | L0 + L1 | row *t* equals `choose(t, 0:t) %% 2` exactly, every row to *t* = 24 |
| 3 | [Forest Fire](sp-03-fire.md) | L0 | burned fraction 0.05 → 0.20 → 0.70 across density 0.50, 0.55, 0.60 and spanning 0 → 1 between 0.55 and 0.60, bracketing *p*<sub>c</sub> ≈ 0.5927 |
| 4 | [Schelling, with geography](sp-04-schelling.md) | L0 | same-type share 0.575 (the random 70/30 baseline) → 0.713 at 30% tolerance |
| 5 | [Wolf–Sheep–Grass](sp-05-wolf-sheep.md) | L2 | `wolf_gain = 10` starves the wolves out; at 20 both persist in a bounded cycle, out of phase (peak cross-correlation at lag −39) |
| 6 | [Ants (pheromone foraging)](sp-06-ants.md) | L2 | 35 of 42 food units taken in 400 ticks; trail strength peaks at 938 and decays as piles are spent |
| 8 | [Sugarscape](sp-08-sugarscape.md) | L2+ | 400 agents fall to a carrying capacity of 191 and hold it; survivors' mean metabolism 2.48 → 1.46 and vision 3.46 → 3.72; one agent per cell at every tick |
| 9 | [Langton's Ant](sp-09-langton.md) | L2+ | cell-for-cell agreement with a reference implementation at 100, 500 and 2000 steps |
| 10 | [Ising (checkerboard)](sp-10-ising.md) | L0 | magnetisation 0.999 → 0.040 across *T*<sub>c</sub> = 2.2692, with the susceptibility two orders of magnitude higher at 2.27–2.6 than either side |
| 11 | [Daisyworld](sp-11-daisyworld.md) | L0 | temperature spans 12.6 while bare rock spans 16.8; the white fraction climbs 0.34 → 0.66 (black 0.55 → 0.22) to hold the middle of the range flat |
| 13 | [Rebellion](sp-13-rebellion.md) | L2+ | quiet ticks 100% → 92% → 56% as legitimacy falls 0.88 → 0.82 → 0.70 |
| 14 | [Vicsek Flocking](sp-14-vicsek-flocking.md) | L2+ | polarisation $\phi$ falls 0.988 → 0.071 across angular noise $\eta \in [0.1, 4.5]$ on a 20×20 continuous torus |
| 15 | [Nagel–Schreckenberg Traffic](sp-15-nagel-schreckenberg-traffic.md) | L2+ | fundamental diagram: free flow $\bar{v} \approx 4.68$ ($\approx v_{\max} - p$), peak flow $J \approx 0.463$ near $\rho = 0.10\text{–}0.15$, then jammed decline |
| 16 | [Rock–Paper–Scissors Lattice](sp-16-rock-paper-scissors-lattice.md) | L0 | 10/10 local lattice runs sustain all three species at tick 500 vs 0/10 well-mixed runs |
| 17 | [Boids Flocking](sp-17-boids.md) | L2+ | alignment drives $\phi \to 1$; separation cuts near-neighbour crowding `1.000 → 0.415` |
| 18 | [Social Force Pedestrians](sp-18-helbing-pedestrians.md) | L2+ | cylindrical corridor (`torus = c(TRUE, FALSE)`): lane order jumps `0.500 → 0.833` with `0.984` efficiency |
| 19 | [Gray–Scott Reaction–Diffusion](sp-19-gray-scott.md) | L0 | Turing spots/stripes (`sd(v) ≈ 0.10`) in Pearson's pattern band `k = 0.060–0.064` |
| 20 | [Bak–Tang–Wiesenfeld Sandpile](sp-20-sandpile.md) | L0 | critical height $z_c = 2.072$ (limit 2.125) and power-law avalanches up to 1,116 topplings |
| 21 | [Diffusion-Limited Aggregation](sp-21-dla.md) | L2 | dendritic cluster of 317 sites with fractal mass–radius slope $D_f = 1.38 < 2$ |
| 22 | [Spatial Prisoner's Dilemma](sp-22-spatial-pd.md) | L0 | cooperator share `0.909 → 0.310 → 0.032` across $b \in [1.5, 2.1]$ (chaotic coexistence at $b = 1.85$) |
| 23 | [Spatial SIR Epidemic](sp-23-sir-spatial.md) | L0 | attack rate jumps `0.065 → 0.710` across exact 2-D bond-percolation threshold $\beta_c = 0.50$ |
| 24 | [2-D Voter Model Coarsening](sp-24-voter-lattice.md) | L0 | logarithmic coarsening of active interfaces `0.439 → 0.220` over 300 ticks |
| 25 | [Slime Mold Aggregation](sp-25-slime-mold.md) | L2 | peak cAMP rises `5.51 → 28.56` as cell count increases `50 → 500` |
| 26 | [Lévy Flight Foraging](sp-26-levy-foraging.md) | L2+ | search efficiency peaks at the Lévy optimum $\mu = 2.0$ (`0.0259`) above ballistic and Brownian walks |
| 27 | [Bilinguals and Language Competition](sp-27-bilingual-ab.md) | L0 | interface decays as $t^{-0.45}$ (curvature-driven limit $t^{-1/2}$) against $t^{-0.08}$ for the voter model on the same lattice |

The numbering follows the design probe, which is why 7 and 12 are missing.
Models 7 (Flocking) and 12 (Traffic) are **continuous-space** and need nothing
from this grammar — they are ordinary column arithmetic and belong with the
non-spatial corpus.

## Running them

```bash
Rscript models/spatial/scripts/sp-01-life.R
```

Each script has its own `library(tidyABM)` and model, prints its table
and writes its page's figures into `figures/`. It needs `tidyABM` and `ggplot2`
installed. See [`scripts/README.md`](scripts/README.md) for runtimes. A frame
of the lattice is drawn with `abm_plot_lattice()` — the patches shaded by a
value, the mobile agents as points on top, several ticks as a strip — and
everything else on the figures is plain ggplot2.

## Watching them

A static frame shows a tick; `abm_view_lattice()` shows the run. It writes a
recorded run to one self-contained HTML file — canvas, play / pause, a tick
slider, a speed control, a legend with the counts at the current tick, and a
readout of whatever cell or agent the pointer is over — that opens from disk
with no server and no network, on a laptop or a phone, in light or dark mode.
Seven of the models have one under [`viewers/`](viewers.md); the
scripts write them alongside the figures.

```r
r <- abm_run(world, go, ticks = 400, seed = 1, record = 2)
abm_view_lattice(r, fill = if_else(grass, 30L, 30L - countdown), agents = TRUE,
                 hover = "energy", labels = c(fill = "grass height"),
                 file = "wolf-sheep.html")
```

The `testthat` cases in
[`../../tests/testthat/test-spatial.R`](../../tests/testthat/test-spatial.R) run
the same checks at reduced scale so the suite stays quick.

## Three places the probe's sketches do not run as written

The 13-model probe was a design document, not tested code. Three of its
sketches need a small correction, and each one is the grammar behaving as
documented rather than a gap:

1. **`rule[[i]]` must be `rule[i]`.** `[[` does not vectorise, so the 1-D CA's
   `rule[[4 * s_w + 2 * s + s_e + 1]]` fails on a population of more than one.
2. **`abm_rules()` is simultaneous.** Daisyworld's sketch computes `albedo` and
   then reads it in `local_t` inside one `abm_rules()` call. Every rule in a
   call sees the state at the *start* of the step, so that needs two calls.
3. **`abm_tell()`'s right-hand side is evaluated in the *sender's* row.** Ants'
   `abm_tell(chemical ~ chemical + 60, to = .cell)` reads the *ant's*
   `chemical`, which does not exist. The deposit is
   `abm_tell(chemical ~ 60, to = .cell, .resolve = "add")`, which increments the
   patch's own value — see [`sp-06-ants.md`](sp-06-ants.md).

Two of the probe's predicted *results* also did not survive contact:

* **Wolf–Sheep's collapse is a bottleneck, not an extinction.** The low end
  behaves as predicted — at `wolf_gain = 10` the wolves starve out. The high end
  does not flip the system to extinction so much as squeeze it: minimum sheep
  fall 101 → 36 → 24 → 2 → 1 as `wolf_gain` goes 20 → 40 → 60 → 100 → 160,
  with wolves peaking at 320. Both populations survive 300 ticks even at 160,
  on the edge of ending.
* **Ants needs an exploration term.** A pure lattice argmax
  (`uphill(chemical)`) traps an ant on a local maximum and it stops finding
  food; the probe flagged this as the likely friction, and it is. Adding a
  small random term inside `uphill()` — the lattice analogue of NetLogo's
  `wiggle` — is what makes trails form at all.
