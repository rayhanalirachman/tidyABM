# 80. Influence Maximisation (Kempe, Kleinberg & Tardos 2003)

**Concept**

- Setup: 1,000 agents on a scale-free network, with a budget for a few starters
- Go: an agent that has just become active gets one chance, with probability $p$, to activate each neighbour
- Output: agents reached from random and from best connected starters

**Package**

```r
world <- abm_setup(
  agents  = abm_agents(n = 1000L, active = FALSE, new = FALSE, deg = 0L, fresh = 0L),
  network = abm_network(type = net, degree = 2),
  globals = list(net = "scale_free", pick = "best connected", starters = 10L, p = 0.1)
)

go <- abm_go(
  abm_neighbours(deg ~ n(), fresh ~ sum(new), .default = 0L),
  abm_rules(new ~ if (.tick == 1) {
    rank(if (pick == "random") runif(n()) else -deg + runif(n(), 0, 0.5)) <= starters
  } else {
    !active & runif(n()) < 1 - (1 - p)^fresh
  }),
  abm_rules(active ~ active | new)
)

campaign <- abm_run(
  world, go, ticks = 500,
  params   = list(pick = c("random", "best connected"), starters = c(1L, 5L, 10L, 20L, 40L)),
  reps     = 200, seed = 1,
  measures = list(reached = ~sum(active)),
  record   = "globals", until = ~.tick > 0 & !any(new), progress = FALSE
)
```

`fresh` counts only the neighbours activated in the last tick, which is what gives each of them a single chance. The paper's own greedy choice of starters is left out: it needs a full set of runs for every candidate.

**Replication**

1,000 agents, $p = 0.1$, 200 seeds; number of agents reached:

| starters | random | best_connected | ratio |
|---:|---:|---:|---:|
| 1 | 2.0 | 14.6 | 7.19 |
| 5 | 10.7 | 40.6 | 3.82 |
| 10 | 21.4 | 61.0 | 2.85 |
| 20 | 40.4 | 84.9 | 2.10 |
| 40 | 77.5 | 124.1 | 1.60 |

One well connected starter reaches seven times as many agents as a random one. The advantage shrinks as starters are added, because the hubs reach the same people.

On a ring the reach of one starter is known exactly, $1 + 2p / (1 - p)$: over 1,000 seeds the model gives 1.51, 2.90 and 9.36 for $p$ = 0.2, 0.5 and 0.8, against 1.50, 3.00 and 9.00.

![80. Influence Maximisation](figures/ns-80-influence-maximisation.png)

**Reproduce:** [`ns-80-influence-maximisation.R`](scripts/ns-80-influence-maximisation.R)

---

← [79. Word of Mouth](ns-79-word-of-mouth.md) · [all models](README.md) · [81. Majority Rule in Groups of Three](ns-81-majority-rule.md) →
