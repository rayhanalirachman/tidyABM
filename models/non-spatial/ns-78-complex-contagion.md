# 78. Complex Contagion (Centola & Macy 2007)

**Concept**

- Setup: 1,000 agents on a ring with 8 neighbours each; a share $p$ of the ties is swapped at random, which keeps every degree
- Go: an agent adopts once `threshold` neighbours have; one agent and all of its neighbours start
- Output: ticks until 99% have adopted, and how often that happens, for thresholds 1, 2 and 3

**Package**

```r
ring_with_swaps <- function(n, k, p, seed) {
  set.seed(seed)
  e <- data.frame(from = rep(seq_len(n), k),
                  to = (rep(seq_len(n), k) + rep(seq_len(k), each = n) - 1) %% n + 1)
  key <- function(a, b) pmin(a, b) * (n + 1) + pmax(a, b)
  for (s in seq_len(round(p * nrow(e) / 2))) {
    repeat {
      i <- sample.int(nrow(e), 2)
      a <- e$from[i[1]]; b <- e$to[i[1]]; c <- e$from[i[2]]; d <- e$to[i[2]]
      new <- key(c(a, c), c(d, b))
      if (a != d && c != b && !any(new %in% key(e$from, e$to))) break
    }
    e$to[i] <- c(d, b)
  }
  e
}

world <- function(p, seed) {
  abm_setup(
    agents  = abm_agents(n = 1000L, adopted = FALSE, seen = 0L),
    network = abm_network(type = "manual", edges = ring_with_swaps(1000, 4, p, seed)),
    globals = list(threshold = 2L, p = p)
  )
}

go <- abm_go(
  abm_rules(adopted ~ TRUE, when = .tick == 1 & .id == 500L),
  abm_neighbours(seen ~ sum(adopted), .default = 0L),
  abm_rules(adopted ~ adopted | seen >= threshold | (.tick == 1 & seen > 0))
)

sweep <- do.call(rbind, lapply(c(0, 0.001, 0.01, 0.03, 0.1, 0.3, 1), function(p) {
  do.call(rbind, lapply(1:10, function(seed) {
    r <- abm_run(world(p, seed), go, ticks = 600, params = list(threshold = 1:3),
                 seed = seed, measures = list(share = ~mean(adopted)),
                 record = "globals", until = ~mean(adopted) >= 0.99,
                 progress = FALSE)$model
    r <- r[!duplicated(r$threshold, fromLast = TRUE), ]
    data.frame(p = p, threshold = r$threshold, done = r$share >= 0.99, ticks = r$tick)
  }))
}))
```

The model is three steps. `ring_with_swaps()` builds the network, because `abm_network()` has no rewired ring.

**Replication**

1,000 agents, 10 networks per $p$; `spread` is the share of runs that reach 99%:

| p | spread_1 | ticks_1 | spread_2 | ticks_2 | spread_3 | ticks_3 |
|---:|---:|---:|---:|---:|---:|---:|
| 0.000 | 1 | 124.0 | 1 | 165.0 | 1.0 | 247.0 |
| 0.001 | 1 | 97.0 | 1 | 165.0 | 1.0 | 246.3 |
| 0.010 | 1 | 30.0 | 1 | 156.0 | 1.0 | 245.1 |
| 0.030 | 1 | 14.6 | 1 | 112.8 | 1.0 | 250.8 |
| 0.100 | 1 | 7.7 | 1 | 44.6 | 0.2 | 202.5 |
| 0.300 | 1 | 5.7 | 1 | 18.5 | 0.0 | NA |
| 1.000 | 1 | 5.0 | 0 | NA | 0.0 | NA |

With a threshold of 1 every added long tie helps. With 2 or more a single long tie carries nothing: it takes about 3% of the ties before threshold 2 speeds up, and on the fully random network it no longer spreads at all. Threshold 3 is stopped by 30%.

![78. Complex Contagion](figures/ns-78-complex-contagion.png)

**Reproduce:** [`ns-78-complex-contagion.R`](scripts/ns-78-complex-contagion.R)

---

← [77. Language Death](ns-77-language-death.md) · [all models](README.md) · [79. Word of Mouth](ns-79-word-of-mouth.md) →
