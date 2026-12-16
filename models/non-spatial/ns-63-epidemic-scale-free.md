# 63. Scale-Free Epidemic Threshold (Pastor-Satorras & Vespignani 2001)

**Concept**

- Setup: two 400-node networks with identical mean degree $\langle k \rangle = 4$
  — a Barabási–Albert scale-free network (`type = "scale_free"`) and a
  homogeneous Poisson / Erdős–Rényi network (`type = "poisson"`), 10% initially
  infected
- Go: each tick infected nodes recover with probability $\gamma = 0.5$ and
  susceptible nodes with $k$ infected neighbours catch infection with
  probability $1 - (1 - \beta)^k$
- Output: endemic prevalence across $\beta \in [0.03, 0.28]$ — scale-free hubs
  sustain endemic infection at $\beta = 0.06\text{–}0.10$ where the same-degree
  Poisson network dies out completely

**Package**

```r
net_sf <- abm_setup(
  agents  = abm_agents(n = 400L, infected = ~runif(n) < 0.1, inf_nbr = 0L),
  network = abm_network(type = "scale_free", degree = 4),
  globals = list(beta = 0.08, gamma = 0.5)
)

go <- abm_go(
  abm_neighbours(inf_nbr ~ sum(infected), .default = 0L),
  abm_rules(
    infected ~ if_else(infected, runif(n()) >= gamma,
                       runif(n()) < 1 - (1 - beta)^inf_nbr)
  )
)

res_sf <- abm_run(
  net_sf, go, ticks = 150,
  params   = list(beta = c(0.03, 0.06, 0.10, 0.14, 0.20, 0.28)),
  reps     = 10, seed = 1,
  measures = list(prev = ~mean(infected)),
  record   = "globals"
)
```

*Two verbs (`abm_neighbours()` + `abm_rules()`), 100% native Rust (0 fallbacks)
with exact `TIDYABM_ENGINE=both` parity.*

**Replication**

400 nodes, mean degree 4, $\gamma = 0.5$, ticks 101–150, 10 seeds:

| $\beta$ | scale-free | Poisson / ER |
|---:|---:|---:|
| 0.03 | 0.000 | 0.000 |
| 0.06 | 0.127 | 0.000 |
| 0.10 | 0.310 | 0.000 |
| 0.14 | 0.415 | 0.101 |
| 0.20 | 0.508 | 0.296 |
| 0.28 | 0.576 | 0.430 |

![63. Scale-free vs Poisson epidemic threshold](figures/ns-63-epidemic-scale-free.png)

**Reproduce:** [`ns-63-epidemic-scale-free.R`](scripts/ns-63-epidemic-scale-free.R)

---

← [62. Lux–Marchesi Financial Market](ns-62-lux-marchesi.md) · [all models](README.md) · [64. Coevolutionary Voter Model](ns-64-coevolutionary-voter.md) →
