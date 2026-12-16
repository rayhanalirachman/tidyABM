# 61. Altruistic Punishment in Public Goods (Fehr & Gächter 2002; Boyd et al. 2003)

**Concept**

- Setup: 200 agents split uniformly among Cooperators (`C`), Punishers (`P`),
  and Defectors (`D`)
- Go: each tick agents form 50 random groups (mean size 4); inside each group
  (`.by = grp`), `C` and `P` contribute 1 to a public pool multiplied by
  $r = 2.4$, `P` pays cost `0.2` to fine each `D` by `fine`, and agents then
  imitate a random peer via the Fermi rule (plus mutation rate `0.01`)
- Output: total cooperation (`C + P`) and punisher share across
  `fine` $\in \{0.0, 0.4, 0.8, 1.2\}$ — free-riding collapses cooperation to
  $1.4\%$ without punishment, while sufficient fines restore cooperation to
  $77\%$

**Package**

```r
pgg <- abm_setup(
  agents = abm_agents(
    n      = 200L,
    strat  = ~sample(c("C", "P", "D"), n, replace = TRUE),
    grp    = 1L,
    payoff = 0
  ),
  globals = list(r_mult = 2.4, fine = 0.8, p_cost = 0.2, beta_im = 2.0, mu_mut = 0.01)
)

go <- abm_go(
  abm_rules(grp ~ sample.int(50L, n(), replace = TRUE)),
  abm_rules(
    payoff ~ r_mult * mean(strat != "D") - as.numeric(strat != "D") -
      if_else(strat == "D", fine * sum(strat == "P"), 0) -
      if_else(strat == "P", p_cost * sum(strat == "D"), 0),
    .by = grp
  ),
  abm_match(
    pair = "random",
    abm_rules(
      strat ~ if_else(runif(n()) < 1 / (1 + exp(-beta_im * (partner_payoff - payoff))),
                      partner_strat, strat),
      when = !is.na(partner_strat)
    )
  ),
  abm_rules(strat ~ sample(c("C", "P", "D"), n(), replace = TRUE),
            when = runif(n()) < mu_mut)
)

sweep <- abm_run(
  pgg, go, ticks = 300,
  params   = list(fine = c(0.0, 0.4, 0.8, 1.2)),
  reps     = 10, seed = 1,
  measures = list(coop = ~mean(strat != "D"), punish = ~mean(strat == "P")),
  record   = "globals"
)
```

*Runs 100% natively in Rust (0 fallbacks) using `abm_rules(..., .by = grp)`.
Note a minor grammar blindspot: `abm_match()` only forms pairs, not exact
equal-sized $k$-groups, so random group IDs via `sample.int()` produce
Poisson-sized groups (mean 4) instead of exact 4-tuples.*

**Replication**

200 agents, 50 groups, $r = 2.4$, punishment cost $0.2$, ticks 201–300, 10 seeds:

| fine | cooperators (`C + P`) | punishers (`P`) |
|---:|---:|---:|
| 0.0 | 0.014 | 0.005 |
| 0.4 | 0.014 | 0.005 |
| 0.8 | 0.510 | 0.265 |
| 1.2 | 0.772 | 0.343 |

![61. Altruistic punishment in public goods](figures/ns-61-altruistic-punishment.png)

**Reproduce:** [`ns-61-altruistic-punishment.R`](scripts/ns-61-altruistic-punishment.R)

---

← [60. Moran Evolutionary Process](ns-60-moran-process.md) · [all models](README.md) · [62. Lux–Marchesi Financial Market](ns-62-lux-marchesi.md) →
