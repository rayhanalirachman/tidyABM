# 72. Nonlinear q-Voter Model (Castellano, Muñoz & Pastor-Satorras 2009)

**Concept**

- Setup: 100 agents, a share $x_0$ of them with opinion 1, well mixed
- Go: each agent asks $q$ others, drawn with repetition; if they agree it takes their opinion, and if they are divided it flips with probability $\varepsilon$
- Output: the chance that opinion 1 takes over, across $x_0$, for $q = 1, 2, 3$ and $\varepsilon = 0$

**Package**

```r
world <- abm_setup(
  agents  = abm_agents(n = 100L, op = ~sample(rep(1:0, c(round(n * x0), n - round(n * x0)))),
                       ones = 0L),
  globals = list(q = 2L, eps = 0, x0 = 0.5)
)

go <- abm_go(
  abm_rules(ones ~ rbinom(n(), q, mean(op))),
  abm_rules(op ~ case_when(
    ones == q ~ 1L,
    ones == 0L ~ 0L,
    runif(n()) < eps ~ 1L - op,
    .default = op
  ))
)

sweep <- abm_run(
  world, go, ticks = 3000,
  params   = list(q = 1:3, x0 = c(0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8)),
  reps     = 200, seed = 1,
  measures = list(share = ~mean(op)),
  record   = "globals", until = ~mean(op) %in% c(0, 1), progress = FALSE
)
```

In a well-mixed population, asking $q$ people with repetition is one binomial draw, so no match is needed. Everybody updates at once, where the paper updates one voter at a time.

**Replication**

100 agents, $\varepsilon = 0$, 200 seeds, run to consensus; share of runs won by opinion 1:

| x0 | q1 | q2 | q3 |
|---:|---:|---:|---:|
| 0.2 | 0.195 | 0.00 | 0.00 |
| 0.3 | 0.270 | 0.00 | 0.00 |
| 0.4 | 0.375 | 0.00 | 0.00 |
| 0.5 | 0.520 | 0.55 | 0.47 |
| 0.6 | 0.615 | 1.00 | 1.00 |
| 0.7 | 0.755 | 1.00 | 1.00 |
| 0.8 | 0.795 | 1.00 | 1.00 |

With $q = 1$ this is the voter model and the chance of winning equals the initial share. From $q = 2$ the majority practically always wins.

![72. Nonlinear q-Voter Model](figures/ns-72-q-voter.png)

**Reproduce:** [`ns-72-q-voter.R`](scripts/ns-72-q-voter.R)

---

← [71. Relative Agreement and Extremism](ns-71-relative-agreement.md) · [all models](README.md) · [73. Voter Model with Zealots](ns-73-zealots.md) →
