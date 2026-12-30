# 82. The Communication Structure of Epistemic Communities (Zollman 2007)

**Concept**

- Setup: 9 scientists with a random Beta belief about a new method that works with probability 0.501, against 0.5 for the old one
- Go: those who think the new method better try it 1,000 times; everybody updates on their own and their neighbours' results
- Output: how often all end up using the better method, and how fast, across the number of neighbours

**Package**

```r
world <- abm_setup(
  agents  = abm_agents(n = 9L, a = ~runif(n, 0, 4), b = ~runif(n, 0, 4),
                       tries = 0, wins = 0, seen_tries = 0, seen_wins = 0),
  network = abm_network(type = "ring", degree = k),
  globals = list(k = 2, edge = 0.001, trials = 1000)
)

go <- abm_go(
  abm_rules(tries ~ if_else(a / (a + b) > 0.5, trials, 0)),
  abm_rules(wins ~ rbinom(n(), tries, 0.5 + edge)),
  abm_neighbours(seen_tries ~ sum(tries), seen_wins ~ sum(wins)),
  abm_rules(a ~ a + wins + seen_wins,
            b ~ b + tries - wins + seen_tries - seen_wins)
)

sweep <- abm_run(
  world, go, ticks = 3000,
  params   = list(k = c(2, 4, 8)),
  reps     = 1000, seed = 1,
  measures = list(using = ~mean(a / (a + b) > 0.5)),
  record   = "globals", until = ~!any(a / (a + b) > 0.5), progress = FALSE
)
```

*On a ring of 9 with 8 neighbours everybody hears everybody, so one global goes from the cycle to the complete network.*

**Replication**

9 scientists, 1,000 seeds, 3,000 ticks; `median_ticks` is the last tick with a doubter, over the runs that found the truth:

| neighbours | found_truth | gave_up | median_ticks |
|---:|---:|---:|---:|
| 2 | 0.531 | 0.469 | 369 |
| 4 | 0.469 | 0.531 | 103 |
| 8 | 0.189 | 0.811 | 0 |

This is Zollman's trade-off: the less scientists hear from each other, the longer they take and the more often they are right. When everybody hears everything, one unlucky round convinces all of them at once and nobody tests the method again. A separate plain-R version gives 0.59, 0.49 and 0.18 over 250 runs.

![82. Epistemic Networks](figures/ns-82-epistemic-networks.png)

**Reproduce:** [`ns-82-epistemic-networks.R`](scripts/ns-82-epistemic-networks.R)

---

← [81. Majority Rule in Groups of Three](ns-81-majority-rule.md) · [all models](README.md)
