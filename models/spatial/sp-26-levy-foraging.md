# 26. Lévy Flight Foraging (Viswanathan et al. 1999)

**Concept**

- Setup: 20 sparse revisitable food targets and 40 foragers on a 50×50
  continuous torus
- Go: each forager maintains a heading $\theta$ and remaining flight length
  drawn from $P(l) \propto l^{-\mu}$ (truncated at 25), steps 1 unit per tick,
  and truncates its flight immediately whenever it detects a target within
  $r_{\text{detect}} = 1.0$
- Output: encounter efficiency (targets found per unit distance) across
  $\mu \in [1.2, 3.5]$, peaking at the Lévy optimum $\mu = 2.0$ between
  near-ballistic ($\mu = 1.2$) and Brownian ($\mu = 3.5$) search

**Package**

```r
levy <- abm_setup(
  agents = list(
    targets  = abm_agents(n = 20L),
    foragers = abm_agents(n = 40L, theta = ~runif(n, -pi, pi),
                          rem = 0, hits = 0L, dist_traveled = 0, near = 0L)
  ),
  space   = abm_space(type = "continuous", dims = c(50, 50), torus = TRUE),
  globals = list(mu = 2.0, r_detect = 1.0)
)

go <- abm_go(
  abm_rules(
    theta ~ if_else(rem <= 0, runif(n(), -pi, pi), theta),
    rem   ~ if_else(rem <= 0, pmin(25, runif(n(), 1e-4, 1)^(-1 / (mu - 1))), rem),
    when  = .group == "foragers"
  ),
  abm_move(to = offset(cos(theta), sin(theta)), who = "foragers"),
  abm_neighbours(near ~ sum(.group == "targets"),
                 within = .group == "targets" & .dist <= r_detect, .default = 0L),
  abm_rules(
    hits          ~ hits + as.integer(near > 0L),
    rem           ~ if_else(near > 0L, 0, rem - 1),
    dist_traveled ~ dist_traveled + 1,
    when = .group == "foragers"
  )
)

sweep <- abm_run(
  levy, go, ticks = 300,
  params   = list(mu = c(1.2, 1.6, 2.0, 2.5, 3.5)),
  reps     = 10, seed = 1,
  measures = list(eff = ~mean(hits / pmax(dist_traveled, 1), na.rm = TRUE)),
  record   = "globals"
)
```

*Multi-group continuous space (`targets` + `foragers`) with radius detection
`.dist <= r_detect` runs 100% natively in Rust (0 fallbacks) with exact
`TIDYABM_ENGINE=both` parity.*

**Replication**

40 foragers, 20 targets on a 50×50 continuous torus, 300 ticks, 10 seeds:

| $\mu$ | encounters / distance |
|---:|---:|
| 1.2 | 0.0249 |
| 1.6 | 0.0258 |
| 2.0 | 0.0259 |
| 2.5 | 0.0240 |
| 3.5 | 0.0228 |

![26. Lévy Flight Foraging](figures/sp-26-levy-foraging.png)

**Reproduce:** [`sp-26-levy-foraging.R`](scripts/sp-26-levy-foraging.R)

---

← [25. Slime Mold Aggregation](sp-25-slime-mold.md) · [all spatial models](README.md) · [27. Bilinguals and Language Competition](sp-27-bilingual-ab.md) →
