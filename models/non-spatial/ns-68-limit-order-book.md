# 68. Maslov Limit Order Book (Maslov 2000)

**Concept**

- Setup: a limit order book represented as a 200-slot agent pool (40 initial
  resting bids and asks around $p = 100$)
- Go: each tick, with probability $q_{\text{lim}} = 0.5$ a new limit order
  occupies the first inactive slot at `last_p ± 1..4`; otherwise a market buy
  or sell executes against the best ask (`which.min`) or best bid (`which.max`),
  updates `last_p`, and deactivates the filled order
- Output: Maslov's zero-intelligence microstructure stylized facts — strong
  negative lag-1 price-change autocorrelation (`-0.478`, bid–ask bounce) and
  heavy-tailed price changes (`excess kurtosis = 6.51`)

**Package**

```r
lob <- abm_setup(
  agents = abm_agents(
    n      = 200L,
    active = ~seq_len(n) <= 40L,
    side   = ~rep(c("bid", "ask"), length.out = n),
    price  = ~if_else(side == "bid", 100 - sample.int(10L, n, replace = TRUE),
                                     100 + sample.int(10L, n, replace = TRUE))
  ),
  globals = list(
    last_p = 100.0, q_lim = 0.5, is_lim = TRUE, is_buy = TRUE,
    target_id = 0L, new_p = 100.0, best_bid = 99.0, best_ask = 101.0, spread = 2.0
  )
)

go <- abm_go(
  abm_global(
    is_lim    ~ (runif(1) < q_lim),
    is_buy    ~ (runif(1) < 0.5),
    best_bid  ~ max(if_else(active & side == "bid", price, -1e9)),
    best_ask  ~ min(if_else(active & side == "ask", price,  1e9)),
    spread    ~ if_else(best_ask < 1e8 & best_bid > -1e8, best_ask - best_bid, NA_real_),
    target_id ~ case_when(
      is_lim & any(!active) ~ .id[which(!active)[1]],
      !is_lim & is_buy & best_ask < 1e8   ~ .id[which.min(if_else(active & side == "ask", price, 1e9))],
      !is_lim & !is_buy & best_bid > -1e8 ~ .id[which.max(if_else(active & side == "bid", price, -1e9))],
      TRUE ~ 0L
    ),
    new_p  ~ if_else(is_buy, last_p - sample.int(4L, 1L), last_p + sample.int(4L, 1L)),
    last_p ~ case_when(
      !is_lim & is_buy & best_ask < 1e8   ~ best_ask,
      !is_lim & !is_buy & best_bid > -1e8 ~ best_bid,
      TRUE ~ last_p
    )
  ),
  abm_rules(
    active ~ if_else(is_lim, TRUE, FALSE),
    side   ~ if_else(is_lim, if_else(is_buy, "bid", "ask"), side),
    price  ~ if_else(is_lim, new_p, price),
    when   = target_id > 0L & .id == target_id
  )
)

res <- abm_run(
  lob, go, ticks = 4000, seed = 1,
  measures = list(p = ~last_p, sp = ~spread, depth = ~sum(active)),
  record   = "globals"
)
```

*Runs 100% natively in Rust (0 fallbacks, `TIDYABM_ENGINE=both` PASS) —
`.id[which.min(...)]`, `.id[which.max(...)]`, and `.id[which(!active)[1]]` all
compile directly. Exposes a mild grammar blindspot: because `abm_birth()`
only clones existing agents rather than spawning from a schema, an order book
that might momentarily empty needs a pre-allocated slot pool (`active = TRUE/FALSE`)
and $O(M)$ linear scans rather than a native priority queue.*

**Replication**

200 order slots, $q_{\text{lim}} = 0.5$, ticks 501–4000:

- Executed trades (nonzero $\Delta p$): **1,249**
- Mean bid–ask spread: **5.13**
- Lag-1 autocorrelation of $\Delta p$: **−0.478** (bid–ask bounce)
- Excess kurtosis of $\Delta p$: **6.51** (Gaussian = 0)

![68. Maslov Limit Order Book](figures/ns-68-limit-order-book.png)

**Reproduce:** [`ns-68-limit-order-book.R`](scripts/ns-68-limit-order-book.R)

---

← [67. Galam Majority Rule](ns-67-galam-majority.md) · [all models](README.md) · [69. DeGroot Learning](ns-69-degroot.md) →
