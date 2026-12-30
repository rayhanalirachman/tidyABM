# 73. Voter Model with Zealots (Mobilia, Petersen & Redner 2007)

**Concept**

- Setup: 200 agents, of whom $z_1$ always hold opinion 1 and $z_0$ always hold 0
- Go: one random agent, if it is not a zealot, copies another random agent
- Output: the long-run distribution of opinion 1 among the free agents, against Beta$(z_1, z_0)$

**Package**

```r
world <- abm_setup(
  agents  = abm_agents(n = 200L, zealot = ~seq_len(n) <= z1 + z0,
                       op = ~if_else(zealot, as.integer(seq_len(n) <= z1),
                                     sample(0:1, n, replace = TRUE))),
  globals = list(z1 = 4L, z0 = 4L, chosen = 0L, model = 0L)
)

go <- abm_go(
  abm_global(chosen ~ sample.int(n(), 1L), model ~ sample.int(n() - 1L, 1L)),
  abm_global(model ~ op[model + (model >= chosen)]),
  abm_rules(op ~ model, when = .id == chosen & !zealot)
)

sweep <- abm_run(
  world, go, ticks = 200000,
  params   = list(z1 = c(1L, 4L, 16L), z0 = c(4L, 16L)),
  reps     = 10, seed = 1,
  measures = list(free1 = ~mean(op[!zealot])),
  record   = "globals", progress = FALSE
)
```

A tick is one update, so the chosen agent and its model are two globals; `model + (model >= chosen)` is a draw from everybody else.

**Replication**

200 agents, 200,000 single updates, the first 10% dropped, 10 seeds:

| z1 | z0 | mean | sd | beta_mean | beta_sd |
|---:|---:|---:|---:|---:|---:|
| 1 | 4 | 0.203 | 0.172 | 0.200 | 0.163 |
| 4 | 4 | 0.503 | 0.172 | 0.500 | 0.167 |
| 16 | 4 | 0.799 | 0.093 | 0.800 | 0.087 |
| 1 | 16 | 0.057 | 0.059 | 0.059 | 0.055 |
| 4 | 16 | 0.203 | 0.094 | 0.200 | 0.087 |
| 16 | 16 | 0.499 | 0.096 | 0.500 | 0.087 |

The number of zealots sets the distribution, not their share of the population. The simulated spread runs a little above the Beta value, which is the limit of a large population.

![73. Voter Model with Zealots](figures/ns-73-zealots.png)

**Reproduce:** [`ns-73-zealots.R`](scripts/ns-73-zealots.R)

---

← [72. Nonlinear q-Voter Model](ns-72-q-voter.md) · [all models](README.md) · [74. CODA Opinion Dynamics](ns-74-coda.md) →
