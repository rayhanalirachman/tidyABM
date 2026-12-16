# 62. Lux–Marchesi Financial Market (Lux & Marchesi 1999)

**Concept**

- Setup: 500 traders divided among Fundamentalists (`F`), Optimistic Chartists
  (`O`), and Pessimistic Chartists (`P`), trading an asset whose fundamental
  value follows a geometric random walk
- Go: each tick `abm_global()` updates the chartist opinion index, order
  imbalance, log return, and price; `abm_rules()` switches traders between
  optimism/pessimism (herding + trend) and between fundamentalism and chartism
  (mispricing vs return volatility)
- Output: stylized facts of financial returns — near-zero lag-1 autocorrelation
  of raw returns (`0.036`), positive volatility clustering (`acf(|r|) = 0.133`),
  and leptokurtic returns (`excess kurtosis = 0.49`)

**Package**

```r
mkt <- abm_setup(
  agents  = abm_agents(n = 500L, kind = ~sample(c("F", "O", "P"), n, replace = TRUE)),
  globals = list(
    price = 10.0, p_fund = 10.0, ret = 0.0,
    x_op = 0.0, prev_imbal = 0.0, imbal = 0.0,
    n_F = 167, n_O = 167, n_P = 166,
    a1 = 2.0, a2 = 1.5, b_adj = 0.02, v1 = 0.12, v2 = 0.05, gamma_f = 0.20
  )
)

go <- abm_go(
  abm_global(
    p_fund ~ p_fund * exp(rnorm(1, 0, 0.004)),
    n_F    ~ sum(kind == "F"),
    n_O    ~ sum(kind == "O"),
    n_P    ~ sum(kind == "P"),
    x_op   ~ (n_O - n_P) / pmax(n_O + n_P, 1),
    imbal  ~ (n_O - n_P) / n(),
    ret    ~ b_adj * (imbal - prev_imbal) + gamma_f * (n_F / n()) * log(p_fund / price) +
             rnorm(1, 0, 0.002 + 0.06 * ((n_O + n_P) / n())^4),
    prev_imbal ~ imbal,
    price  ~ pmax(0.5, price * exp(ret))
  ),
  abm_rules(
    kind ~ case_when(
      kind == "P" & runif(n()) < v1 * exp(a1 * x_op + a2 * ret / 0.01) / (1 + exp(a1 * x_op + a2 * ret / 0.01)) ~ "O",
      kind == "O" & runif(n()) < v1 * exp(-a1 * x_op - a2 * ret / 0.01) / (1 + exp(-a1 * x_op - a2 * ret / 0.01)) ~ "P",
      kind == "F" & runif(n()) < v2 * (0.005 + (1 - exp(-abs(ret) / 0.006))) ~ if_else(ret >= 0, "O", "P"),
      kind != "F" & runif(n()) < v2 * (0.015 + (1 - exp(-abs(log(price / p_fund)) / 0.06))) ~ "F",
      TRUE ~ kind
    )
  )
)

res <- abm_run(
  mkt, go, ticks = 2500, seed = 1,
  measures = list(log_ret = ~ret, p = ~price, chartist = ~mean(kind != "F")),
  record   = "globals"
)
```

*Two verbs (`abm_global()` + `abm_rules()`), 100% native Rust (0 fallbacks)
with exact `TIDYABM_ENGINE=both` parity.*

**Replication**

500 traders, ticks 501–2500 (2,000 steps):

- Excess kurtosis: **0.49** (Gaussian = 0)
- Lag-1 autocorrelation of raw returns: **0.036**
- Lag-1 autocorrelation of $|r_t|$: **0.133** (volatility clustering)

![62. Lux–Marchesi Financial Market](figures/ns-62-lux-marchesi.png)

**Reproduce:** [`ns-62-lux-marchesi.R`](scripts/ns-62-lux-marchesi.R)

---

← [61. Altruistic Punishment in Public Goods](ns-61-altruistic-punishment.md) · [all models](README.md) · [63. Scale-Free Epidemic Threshold](ns-63-epidemic-scale-free.md) →
