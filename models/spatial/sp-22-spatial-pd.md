# 22. Spatial Prisoner's Dilemma (Nowak & May 1992)

**Concept**

- Setup: a 40×40 Moore torus (8 neighbours plus self), 90% cooperators and 10%
  defectors
- Go: each tick every cell sums its Prisoner's Dilemma payoff against its Moore
  neighbourhood ($R = 1, T = b, S = 0, P = 0$), then adopts the strategy of the
  highest-payoff cell in its neighbourhood
- Output: cooperator share across temptation $b \in [1.5, 2.1]$ — spatial
  clustering sustains cooperators up to $b \approx 2.0$ (with chaotic
  coexistence around $b = 1.85$), whereas well-mixed PD collapses to 0 for all
  $b > 1$

**Package**

```r
spd <- abm_setup(
  agents  = abm_agents(coop = ~runif(n) < 0.9, n_coop = 0L, payoff = 0,
                       best_pay = 0, best_coop = TRUE),
  space   = abm_space(type = "grid", dims = c(40, 40), diagonals = TRUE, torus = TRUE),
  globals = list(b = 1.85)
)

go <- abm_go(
  abm_neighbours(n_coop ~ sum(coop), .default = 0L),
  abm_rules(payoff ~ if_else(coop, n_coop + 1, b * n_coop)),
  abm_neighbours(
    best_pay  ~ max(payoff),
    best_coop ~ coop[which.max(payoff)]
  ),
  abm_rules(coop ~ if_else(best_pay > payoff, best_coop, coop))
)

sweep <- abm_run(
  spd, go, ticks = 80,
  params   = list(b = c(1.5, 1.7, 1.85, 1.95, 2.1)),
  seed     = 1,
  measures = list(coop_share = ~mean(coop)),
  record   = "globals"
)
```

*Exposes a Rust compiler blindspot: `coop[which.max(payoff)]` (argmax-copy of
the best neighbour's column) inside `abm_neighbours()` is not compiled to Rust
and falls back to R every tick (100 fallbacks in 100 ticks), though it passes
`TIDYABM_ENGINE=both` parity.*

**Replication**

40×40 Moore torus, ticks 51–80:

| temptation $b$ | cooperator share |
|---:|---:|
| 1.50 | 0.909 |
| 1.70 | 0.700 |
| 1.85 | 0.310 |
| 1.95 | 0.308 |
| 2.10 | 0.032 |

![22. Nowak–May Spatial Prisoner's Dilemma](figures/sp-22-spatial-pd.png)

**Reproduce:** [`sp-22-spatial-pd.R`](scripts/sp-22-spatial-pd.R)

---

← [21. Diffusion-Limited Aggregation](sp-21-dla.md) · [all spatial models](README.md) · [23. Spatial SIR Epidemic](sp-23-sir-spatial.md) →
