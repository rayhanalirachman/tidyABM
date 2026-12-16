# 23. Spatial SIR Epidemic (Grassberger 1983; Rhodes & Anderson 1996)

**Concept**

- Setup: a 50×50 open von Neumann lattice of susceptibles with one central
  infected site at `(25, 25)`
- Go: each tick an infected site transmits independently with probability
  $\beta$ to each susceptible neighbour (so a site with $k$ infected neighbours
  becomes infected with probability $1 - (1 - \beta)^k$) and recovers after one
  tick
- Output: final attack rate across $\beta \in [0.35, 0.80]$, reproducing the
  exact 2-D square-lattice bond-percolation threshold $\beta_c = 0.50$

**Package**

```r
grid_sir <- abm_setup(
  agents  = abm_agents(state = "S", inf_nbr = 0L, seeded = FALSE),
  space   = abm_space(type = "grid", dims = c(50, 50), diagonals = FALSE, torus = FALSE),
  globals = list(beta = 0.55)
)

go <- abm_go(
  abm_rules(state ~ if_else(.x == 25L & .y == 25L, "I", state), seeded ~ TRUE,
            when = !seeded),
  abm_neighbours(inf_nbr ~ sum(state == "I"), .default = 0L),
  abm_rules(
    state ~ case_when(
      state == "I" ~ "R",
      state == "S" & inf_nbr > 0L & runif(n()) < 1 - (1 - beta)^inf_nbr ~ "I",
      TRUE ~ state
    )
  )
)

sweep <- abm_run(
  grid_sir, go, ticks = 120,
  params   = list(beta = c(0.35, 0.45, 0.50, 0.55, 0.65, 0.80)),
  reps     = 10, seed = 1,
  measures = list(attack_rate = ~mean(state != "S")),
  record   = "globals"
)
```

*Clean L0 lattice model running 100% natively in Rust (0 fallbacks) with exact
`TIDYABM_ENGINE=both` parity.*

**Replication**

50×50 open von Neumann lattice, 1-tick infectious period, 10 seeds:

| $\beta$ | final attack rate |
|---:|---:|
| 0.35 | 0.006 |
| 0.45 | 0.065 |
| 0.50 | 0.272 |
| 0.55 | 0.710 |
| 0.65 | 0.776 |
| 0.80 | 0.997 |

![23. Spatial SIR Epidemic](figures/sp-23-sir-spatial.png)

**Reproduce:** [`sp-23-sir-spatial.R`](scripts/sp-23-sir-spatial.R)

---

← [22. Spatial Prisoner's Dilemma](sp-22-spatial-pd.md) · [all spatial models](README.md) · [24. 2-D Voter Model Coarsening](sp-24-voter-lattice.md) →
