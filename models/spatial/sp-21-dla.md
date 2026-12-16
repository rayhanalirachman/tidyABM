# 21. Diffusion-Limited Aggregation (Witten & Sander 1981)

**Concept**

- Setup: a 61×61 von Neumann lattice (`on = "patches"`) with a single seed at
  the centre `(31, 31)` and 450 random walkers
- Go: each tick patches count adjacent stuck neighbours, free walkers take one
  random lattice step, and any walker landing next to the cluster permanently
  sticks its current patch via `abm_tell(stuck ~ TRUE, to = .cell)`
- Output: a branching dendritic aggregate of 317 sites whose mass–radius scaling
  slope $D_f \approx 1.38$ sits well below a compact 2-D disk ($D = 2$)

**Package**

```r
dla <- abm_setup(
  agents = list(
    patches = abm_agents(stuck = FALSE, adj = 0L, seeded = FALSE),
    walkers = abm_agents(n = 450L, attached = FALSE)
  ),
  space = abm_space(type = "grid", dims = c(61, 61), diagonals = FALSE,
                    torus = TRUE, on = "patches")
)

go <- abm_go(
  abm_rules(stuck ~ (.x == 31L & .y == 31L), seeded ~ TRUE,
            when = .group == "patches" & !seeded),
  abm_neighbours(adj ~ sum(stuck), .default = 0L),
  abm_move(to = "random_neighbour", who = "walkers", when = !attached),
  abm_tell(stuck ~ TRUE, to = .cell,
           when = .group == "walkers" & !attached & (cell_adj > 0L | cell_stuck)),
  abm_rules(attached ~ TRUE,
            when = .group == "walkers" & !attached & (cell_adj > 0L | cell_stuck))
)

snap <- abm_run(
  dla, go, ticks = 1200, seed = 1,
  measures = list(cluster = ~sum(stuck, na.rm = TRUE)),
  record   = "final"
)
```

*Surfaced two real package blindspots: (1) adding `within = .group == "patches"`
to `abm_neighbours()` on a grid bypasses the $O(N)$ lattice CSR and triggers an
$O(N^2)$ all-pairs scan; (2) without `within =`, `abm_neighbours(adj ~ sum(stuck),
.default = 0L)` on a multi-group (`on = "patches"`) grid falls back to R instead
of running in the Rust kernel.*

**Replication**

61×61 von Neumann lattice, 450 random walkers, 1200 ticks:

| radius $r$ | cluster mass $M(r)$ |
|---:|---:|
| 4 | 32 |
| 6 | 57 |
| 8 | 79 |
| 12 | 141 |
| 16 | 225 |
| 20 | 288 |

Total cluster size: **317**, log–log mass–radius slope $D_f = \mathbf{1.38}$.

![21. Diffusion-Limited Aggregation](figures/sp-21-dla.png)

**Reproduce:** [`sp-21-dla.R`](scripts/sp-21-dla.R)

---

← [20. Bak–Tang–Wiesenfeld Sandpile](sp-20-sandpile.md) · [all spatial models](README.md) · [22. Spatial Prisoner's Dilemma](sp-22-spatial-pd.md) →
