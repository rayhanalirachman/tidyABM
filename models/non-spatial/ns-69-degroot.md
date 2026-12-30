# 69. DeGroot Learning (DeGroot 1974)

**Concept**

- Setup: 200 agents with a belief drawn from $[0, 1]$, on a random regular, scale-free or ring network
- Go: everybody replaces their belief by the average of their own and their neighbours'
- Output: the consensus, against the exact value $\sum (d_i + 1)\, b_i(0) / \sum (d_i + 1)$, and the ticks needed to reach it

**Package**

```r
world <- abm_setup(
  agents  = abm_agents(n = 200L, belief = ~runif(n), b0 = ~belief,
                       total = 0, deg = 0L),
  network = abm_network(type = net, degree = 4),
  globals = list(net = "scale_free")
)

go <- abm_go(
  abm_neighbours(total ~ sum(belief), deg ~ n(), .default = 0),
  abm_rules(belief ~ (belief + total) / (1 + deg))
)

sweep <- abm_run(
  world, go, ticks = 5000,
  params   = list(net = c("regular", "scale_free", "ring")),
  reps     = 10, seed = 1,
  measures = list(
    spread     = ~max(belief) - min(belief),
    consensus  = ~mean(belief),
    exact      = ~sum((deg + 1) * b0) / sum(deg + 1),
    top_weight = ~max(deg + 1) / sum(deg + 1)
  ),
  record = "globals", until = ~max(belief) - min(belief) < 1e-3,
  progress = FALSE
)
```

The total and the count come from one `abm_neighbours()` step, and the agent adds itself in the rule. `b0` keeps the first belief so the exact consensus can be a measure.

**Replication**

200 agents, 10 seeds, run until all beliefs lie within 0.001. `error` is the distance from the exact consensus and `top_weight` the share of it owed to the best connected agent:

| net | ticks | error | top_weight |
|---:|---:|---:|---:|
| scale_free | 14.1 | 2.2e-06 | 0.026 |
| regular | 36.2 | 2.2e-17 | 0.005 |
| ring | 4047.8 | 1.4e-16 | 0.005 |

All three networks land on the exact value; what is left on the scale-free one is the stopping rule. Its best connected agent counts about five times as much as an average agent (1/200), and the ring needs about 4,000 ticks because news travels only between close neighbours.

![69. DeGroot Learning](figures/ns-69-degroot.png)

**Reproduce:** [`ns-69-degroot.R`](scripts/ns-69-degroot.R)

---

← [68. Maslov Limit Order Book](ns-68-limit-order-book.md) · [all models](README.md) · [70. Friedkin–Johnsen Influence](ns-70-friedkin-johnsen.md) →
