# 20. Bak–Tang–Wiesenfeld Sandpile (Bak, Tang & Wiesenfeld 1987)

**Concept**

- Setup: a 25×25 open von Neumann lattice (`torus = FALSE`, so grains toppling
  off the boundary are dissipated), initialised with $z \in \{0, 1, 2, 3\}$
- Go: whenever no cell is unstable ($z < 4$ everywhere), drop one grain on a
  random cell; whenever any cell has $z \ge 4$, all unstable cells topple
  simultaneously ($z \to z - 4$) and pass one grain to each neighbour
- Output: self-organised criticality — mean height converges to $z_c \approx
  2.07$ (thermodynamic limit $2.125$) and avalanche sizes follow a heavy-tailed
  power law spanning three orders of magnitude

**Package**

```r
pile <- abm_setup(
  agents  = abm_agents(z = ~sample(0:3, n, replace = TRUE), inflow = 0L),
  space   = abm_space(type = "grid", dims = c(25, 25), diagonals = FALSE, torus = FALSE),
  globals = list(drop_id = 0L, av_size = 0L)
)

go <- abm_go(
  abm_global(drop_id ~ sample.int(n(), 1L), av_size ~ 0L),
  abm_rules(z ~ z + 1L, when = .id == drop_id),
  abm_repeat(
    abm_global(av_size ~ av_size + sum(z >= 4L)),
    abm_neighbours(inflow ~ sum(z >= 4L), .default = 0L),
    abm_rules(z ~ if_else(z >= 4L, z - 4L, z) + inflow),
    until = all(z < 4L),
    max = 500L
  )
)

res <- abm_run(
  pile, go, ticks = 1000, seed = 1,
  measures = list(mean_z = ~mean(z)),
  record   = "globals"
)
```

*`abm_repeat(..., until = all(z < 4L), max = 500L)` relaxes each avalanche to
complete stability inside a single tick, running 100% natively in Rust with
zero fallbacks.*

**Replication**

25×25 open von Neumann lattice, ticks 3001–15000 (stationary critical regime):

- Mean height $z_c$: **2.072** (2-D BTW thermodynamic limit $\approx 2.125$)
- Avalanches recorded: **428**
- Median / 90th percentile / max avalanche size: **36 / 306 / 1116** topplings

![20. Bak–Tang–Wiesenfeld sandpile](figures/sp-20-sandpile.png)

**Reproduce:** [`sp-20-sandpile.R`](scripts/sp-20-sandpile.R)

---

← [19. Gray–Scott Reaction–Diffusion](sp-19-gray-scott.md) · [all spatial models](README.md) · [21. Diffusion-Limited Aggregation](sp-21-dla.md) →
