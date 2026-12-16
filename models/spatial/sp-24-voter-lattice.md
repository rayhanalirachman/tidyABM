# 24. 2-D Voter Model Coarsening (Clifford & Sudbury 1973; Holley & Liggett 1975)

**Concept**

- Setup: a 50×50 von Neumann torus of binary opinions `0` / `1`
- Go: each tick half the sites copy a random neighbour's opinion via
  `abm_match(pair = "network", ...)`; `abm_neighbours()` then computes the
  active interface density $\rho(t)$ (fraction of discordant edges)
- Output: slow logarithmic coarsening $\rho(t) \sim 1/\ln t$ — dropping from
  $0.500$ (random) to $0.220$ by tick 300

**Package**

```r
voter <- abm_setup(
  agents = abm_agents(op = ~sample(c(0L, 1L), n, replace = TRUE), diff_frac = 0.5),
  space  = abm_space(type = "grid", dims = c(50, 50), diagonals = FALSE, torus = TRUE)
)

go <- abm_go(
  abm_match(
    pair = "network",
    abm_rules(op ~ partner_op, when = !is.na(partner_op) & runif(n()) < 0.5)
  ),
  abm_neighbours(diff_frac ~ mean(op != own_op), .default = 0)
)

res <- abm_run(
  voter, go, ticks = 300, reps = 5, seed = 1,
  measures = list(interface = ~mean(diff_frac)),
  record   = "globals"
)
```

*Two verbs (`abm_match(pair = "network", ...)` + `abm_neighbours()`), 100%
native Rust with zero fallbacks and exact `TIDYABM_ENGINE=both` parity.*

**Replication**

50×50 von Neumann torus, 5 seeds, active interface density $\rho(t)$:

| tick | interface density $\rho(t)$ |
|---:|---:|
| 1 | 0.439 |
| 5 | 0.362 |
| 20 | 0.292 |
| 50 | 0.274 |
| 100 | 0.250 |
| 200 | 0.225 |
| 300 | 0.220 |

![24. 2-D Voter Model Coarsening](figures/sp-24-voter-lattice.png)

**Reproduce:** [`sp-24-voter-lattice.R`](scripts/sp-24-voter-lattice.R)

---

← [23. Spatial SIR Epidemic](sp-23-sir-spatial.md) · [all spatial models](README.md) · [25. Slime Mold Aggregation](sp-25-slime-mold.md) →
