# 66. Yard-Sale Wealth Condensation (Chakraborti 2002; Boghosian 2014)

**Concept**

- Setup: 200 agents starting with identical wealth $w = 1.0$
- Go: each tick random pairs wager $20\%$ of the *poorer* partner's wealth on a
  fair coin flip (strictly conserving total wealth at 200.0), followed by a flat
  wealth tax $\tau$ redistributed equally across all agents
- Output: Gini coefficient and top-1% wealth share across $\tau \in
  \{0, 0.002, 0.01, 0.05\}$ — with $\tau = 0$, fair bets alone drive wealth
  condensation (`Gini = 0.861` by tick 400), while even a $0.2\text{–}1\%$ tax
  stabilises the distribution

**Package**

```r
econ <- abm_setup(
  agents  = abm_agents(n = 200L, w = 1.0),
  globals = list(f_bet = 0.20, tau = 0.0, mean_w = 1.0)
)

go <- abm_go(
  abm_match(
    pair = "random",
    abm_rules(
      w ~ w + if_else((runif(1) < 0.5) == (.id == min(.id)),
                      f_bet * min(w), -f_bet * min(w))
    )
  ),
  abm_global(mean_w ~ mean(w)),
  abm_rules(w ~ (1 - tau) * w + tau * mean_w)
)

gini <- function(x) {
  x <- sort(x)
  n <- length(x)
  sum((2 * seq_len(n) - n - 1) * x) / (n * sum(x))
}

sweep <- abm_run(
  econ, go, ticks = 400,
  params   = list(tau = c(0.0, 0.002, 0.01, 0.05)),
  reps     = 5, seed = 1,
  measures = list(
    gini  = ~gini(w),
    top1  = ~sum(sort(w, decreasing = TRUE)[1:2]) / sum(w),
    total = ~sum(w)
  ),
  record = "globals"
)
```

*Pairwise conservative exchange (`runif(1) < 0.5` shared across the 2-row
pair, sign chosen by `.id == min(.id)`) runs 100% natively in Rust (0 fallbacks)
with exact `TIDYABM_ENGINE=both` parity.*

**Replication**

200 agents, equal initial wealth $w = 1$, $f_{\text{bet}} = 0.20$, tick 400, 5 seeds:

| tax $\tau$ | Gini | top 1% share | total wealth |
|---:|---:|---:|---:|
| 0.000 | 0.861 | 0.155 | 200.0 |
| 0.002 | 0.699 | 0.116 | 200.0 |
| 0.010 | 0.478 | 0.052 | 200.0 |
| 0.050 | 0.266 | 0.028 | 200.0 |

![66. Yard-Sale wealth condensation](figures/ns-66-yard-sale.png)

**Reproduce:** [`ns-66-yard-sale.R`](scripts/ns-66-yard-sale.R)

---

← [65. Bush–Mosteller Learning in PD](ns-65-reinforcement-pd.md) · [all models](README.md) · [67. Galam Majority Rule](ns-67-galam-majority.md) →
