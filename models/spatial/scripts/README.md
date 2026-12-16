# Spatial reproduction scripts

One script per spatial model, at the size and seed that produced the numbers on
the model's page. Each script prints its table and then writes its figures,
`../figures/<same name>.png` and, where the page shows the lattice itself,
`../figures/<same name>-lattice.png`.

Run any of them with `Rscript <file>`, from the repository root or from this
directory:

```bash
Rscript models/spatial/scripts/sp-01-life.R
```

Every script carries its own `library(tidyABM)` and model. The one shared file
is [`../../fig_file.R`](../../fig_file.R), which says where a figure goes. They need `tidyABM` and `ggplot2` installed.

The `testthat` cases in
[`../../../tests/testthat/test-spatial.R`](../../../tests/testthat/test-spatial.R)
run the same checks at reduced scale so the suite stays quick; these are the
full runs.

| script | model | tier | runtime | figures | viewer |
|---|---|---|---|---|---|
| `sp-01-life.R` | [1. Conway's Game of Life](../sp-01-life.md) | L0 | 40 s | `sp-01-life.png`, `sp-01-life-lattice.png`, `sp-01-life-strip.png` | `01-life.html` |
| `sp-02-ca1d.R` | [2. Elementary 1-D CA, rules 90 and 30](../sp-02-ca1d.md) | L0 + L1 | 2 s | `sp-02-ca1d.png` | |
| `sp-03-fire.R` | [3. Forest Fire, density sweep](../sp-03-fire.md) | L0 | 50 s | `sp-03-fire.png`, `sp-03-fire-lattice.png`, `sp-03-fire-strip.png` | `03-fire.html` |
| `sp-04-schelling.R` | [4. Schelling with geography, tolerance sweep](../sp-04-schelling.md) | L0 | 7 s | `sp-04-schelling.png`, `sp-04-schelling-lattice.png` | `04-schelling.html` |
| `sp-05-wolf-sheep.R` | [5. Wolf–Sheep–Grass, three regimes](../sp-05-wolf-sheep.md) | L2 | 26 s | `sp-05-wolf-sheep.png`, `sp-05-wolf-sheep-lattice.png`, `sp-05-wolf-sheep-strip.png` | `05-wolf-sheep.html` |
| `sp-06-ants.R` | [6. Ants, pheromone foraging](../sp-06-ants.md) | L2 | 21 s | `sp-06-ants.png`, `sp-06-ants-lattice.png`, `sp-06-ants-strip.png` | `06-ants.html` |
| `sp-08-sugarscape.R` | [8. Sugarscape, carrying capacity](../sp-08-sugarscape.md) | L2+ | 17 s | `sp-08-sugarscape.png`, `sp-08-sugarscape-lattice.png`, `sp-08-sugarscape-strip.png` | `08-sugarscape.html` |
| `sp-09-langton.R` | [9. Langton's Ant, against a reference](../sp-09-langton.md) | L2+ | 75 s | `sp-09-langton.png` | |
| `sp-10-ising.R` | [10. Ising, temperature sweep](../sp-10-ising.md) | L0 | 12 s | `sp-10-ising.png`, `sp-10-ising-lattice.png` | |
| `sp-11-daisyworld.R` | [11. Daisyworld, luminosity sweep](../sp-11-daisyworld.md) | L0 | 110 s | `sp-11-daisyworld.png` | |
| `sp-13-rebellion.R` | [13. Rebellion, legitimacy sweep](../sp-13-rebellion.md) | L2+ | 55 s | `sp-13-rebellion.png`, `sp-13-rebellion-lattice.png` | `13-rebellion.html` |
| `sp-14-vicsek-flocking.R` | [14. Vicsek Flocking, noise sweep](../sp-14-vicsek-flocking.md) | L2+ | 2 s | `sp-14-vicsek-flocking.png` | |
| `sp-15-nagel-schreckenberg-traffic.R` | [15. Nagel–Schreckenberg Traffic, fundamental diagram](../sp-15-nagel-schreckenberg-traffic.md) | L2+ | 3 s | `sp-15-nagel-schreckenberg-traffic.png` | |
| `sp-16-rock-paper-scissors-lattice.R` | [16. Rock–Paper–Scissors Lattice, local vs well-mixed](../sp-16-rock-paper-scissors-lattice.md) | L0 | 2 s | `sp-16-rock-paper-scissors-lattice.png`, `sp-16-rock-paper-scissors-lattice-grid.png` | |
| `sp-17-boids.R` | [17. Boids Flocking, alignment vs separation](../sp-17-boids.md) | L2+ | 2 s | `sp-17-boids.png` | |
| `sp-18-helbing-pedestrians.R` | [18. Social Force Pedestrians, lane formation](../sp-18-helbing-pedestrians.md) | L2+ | 2 s | `sp-18-helbing-pedestrians.png` | |
| `sp-19-gray-scott.R` | [19. Gray–Scott Reaction–Diffusion, k sweep](../sp-19-gray-scott.md) | L0 | 2 s | `sp-19-gray-scott.png` | |
| `sp-20-sandpile.R` | [20. Bak–Tang–Wiesenfeld Sandpile, avalanches](../sp-20-sandpile.md) | L0 | 1 s | `sp-20-sandpile.png` | |
| `sp-21-dla.R` | [21. Diffusion-Limited Aggregation, fractal cluster](../sp-21-dla.md) | L2 | 1 s | `sp-21-dla.png` | |
| `sp-22-spatial-pd.R` | [22. Spatial Prisoner's Dilemma, b sweep](../sp-22-spatial-pd.md) | L0 | 5 s | `sp-22-spatial-pd.png` | |
| `sp-23-sir-spatial.R` | [23. Spatial SIR Epidemic, percolation sweep](../sp-23-sir-spatial.md) | L0 | 2 s | `sp-23-sir-spatial.png` | |
| `sp-24-voter-lattice.R` | [24. 2-D Voter Model Coarsening](../sp-24-voter-lattice.md) | L0 | 1 s | `sp-24-voter-lattice.png` | |
| `sp-25-slime-mold.R` | [25. Slime Mold Aggregation, density sweep](../sp-25-slime-mold.md) | L2 | 2 s | `sp-25-slime-mold.png` | |
| `sp-26-levy-foraging.R` | [26. Lévy Flight Foraging, mu sweep](../sp-26-levy-foraging.md) | L2+ | 2 s | `sp-26-levy-foraging.png` | |

Runtimes are wall-clock on a two-core container and include the figures, which
in a few cases means one extra run at the headline parameters (Langton's Ant
runs on to 11,500 steps for its picture). A `-lattice` figure is one frame of
the world drawn with `abm_plot_lattice()`, a `-strip` figure several ticks of
it side by side, and a viewer is the recorded run written to
[`../viewers/`](../viewers/README.md) with `abm_view_lattice()`.

## A note on cost

Rebellion's vision-radius count uses torus-aware `.dist <= vision` inside
`abm_neighbours(within = ...)`, which is AST-recognised and resolved via spatial
cell bucketing rather than an $O(N^2)$ scan. Mobile agents reading their current
patch use `cell_<col>` directly (linear in agent count), and co-location joins
of the shape `within = .id == own_.cell` remain hash-joined in linear time.

Models 7 (Flocking) and 12 (Traffic) from the design probe are continuous-space
models (now also directly supported via `abm_space(type = "continuous", ...)`
and `abm_move(to = offset(...) | forward(...))`).
