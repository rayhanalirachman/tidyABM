# 67. Galam Majority Rule (Galam 2002)

**Concept**

- Setup: 400 agents, an initial fraction $p_0$ holding opinion `1` and the rest
  `0`, with pre-assigned group labels `grp = rep(1:100, each = 4)`
- Go: each tick `abm_rules(grp ~ sample(grp))` shuffles the population into 100
  exact groups of 4, and `abm_rules(op ~ as.integer(sum(op) >= 2L), .by = grp)`
  sets each group to its local majority with 2–2 ties broken in favour of `1`
- Output: final share of opinion `1` across $p_0 \in [0.15, 0.40]$, reproducing
  Galam's exact shifted threshold $p_c = \frac{5 - \sqrt{13}}{6} \approx 0.2324$

**Package**

```r
galam <- abm_setup(
  agents  = abm_agents(n = 400L, op = ~as.integer(runif(n) < p0),
                       grp = ~rep(seq_len(100L), each = 4L)),
  globals = list(p0 = 0.25)
)

go <- abm_go(
  abm_rules(grp ~ sample(grp)),
  abm_rules(op ~ as.integer(sum(op) >= 2L), .by = grp)
)

sweep <- abm_run(
  galam, go, ticks = 25,
  params   = list(p0 = c(0.15, 0.20, 0.23, 0.26, 0.30, 0.40)),
  reps     = 40, seed = 1,
  measures = list(share1 = ~mean(op)),
  record   = "globals"
)
```

*Two lines in `abm_go()` — `sample(grp)` permutes exact equal-sized groups
natively in Rust, and `.by = grp` evaluates the majority rule with 0 R
fallbacks and exact `TIDYABM_ENGINE=both` parity.*

**Replication**

400 agents, exact size-4 groups, 2–2 ties to opinion `1`, 40 seeds
($p_c = 0.2324$):

| initial $p_0$ | final share of opinion 1 |
|---:|---:|
| 0.15 | 0.000 |
| 0.20 | 0.050 |
| 0.23 | 0.450 |
| 0.26 | 0.850 |
| 0.30 | 0.975 |
| 0.40 | 1.000 |

![67. Galam majority rule](figures/ns-67-galam-majority.png)

**Reproduce:** [`ns-67-galam-majority.R`](scripts/ns-67-galam-majority.R)

---

← [66. Yard-Sale Wealth Condensation](ns-66-yard-sale.md) · [all models](README.md) · [68. Maslov Limit Order Book](ns-68-limit-order-book.md) →
