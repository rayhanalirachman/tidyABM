# 74. CODA: Continuous Opinions, Discrete Actions (Martins 2008)

**Concept**

- Setup: 400 agents with a belief in log-odds, counted in steps of $\ln(\alpha / (1 - \alpha))$
- Go: each agent sees the choice, not the belief, of one random neighbour and moves one step towards it
- Output: the share holding the minority choice, the distance from changing one's mind and the share more than 99.9% certain

**Package**

```r
world <- abm_setup(
  agents  = abm_agents(n = 400L, steps = ~runif(n, -1, 1)),
  network = abm_network(type = net, degree = k),
  globals = list(net = "ring", k = 4, alpha = 0.7)
)

go <- abm_go(
  abm_match(
    pair = "network",
    abm_rules(steps ~ steps + sign(partner_steps))
  )
)

sweep <- abm_run(
  world, go, ticks = 500,
  params   = list(net = c("ring", "regular"), k = c(4, 100)),
  reps     = 20, seed = 1,
  measures = list(
    minority = ~min(mean(steps > 0), mean(steps < 0)),
    distance = ~mean(abs(steps)),
    certain  = ~mean(plogis(abs(steps) * log(alpha / (1 - alpha))) > 0.999)
  ),
  record = "globals", progress = FALSE
)
```

*Bayes' rule is a single addition once beliefs are counted in steps, so the whole tick is one match with one rule. The paper uses a square lattice; here the comparison is between a ring and a random regular network.*

**Replication**

400 agents, $\alpha = 0.7$, 500 ticks, 20 seeds; `k` is the number of neighbours and `distance` is in steps:

| net | k | minority | distance | certain |
|---:|---:|---:|---:|---:|
| regular | 4 | 0.415 | 300.828 | 0.971 |
| ring | 4 | 0.453 | 388.930 | 0.976 |
| regular | 100 | 0.000 | 482.793 | 1.000 |
| ring | 100 | 0.233 | 399.894 | 0.994 |

With four neighbours both choices survive, and nearly everybody becomes almost certain: agents deep inside a group of like-minded neighbours only ever see their own choice confirmed. With 100 random neighbours nobody is shielded and one choice takes over.

![74. CODA Opinion Dynamics](figures/ns-74-coda.png)

**Reproduce:** [`ns-74-coda.R`](scripts/ns-74-coda.R)

---

← [73. Voter Model with Zealots](ns-73-zealots.md) · [all models](README.md) · [75. Assimilation and Contrast](ns-75-assimilation-contrast.md) →
