# 76. Three-State Constrained Voter (Vazquez, Krapivsky & Redner 2003)

**Concept**

- Setup: 100 agents, a share $z$ of centrists and the rest split evenly between left and right
- Go: random pairs meet; a centrist and an extremist settle on the opinion of one of them, at random, while left and right do not interact
- Output: how often a run ends all centrist, all on one extreme, or frozen with left and right side by side

**Package**

```r
world <- abm_setup(
  agents  = abm_agents(n = 100L, op = ~sample(rep(c(0, -1, 1),
              c(n - 2 * round(n * (1 - z) / 2), rep(round(n * (1 - z) / 2), 2))))),
  globals = list(z = 0.5)
)

go <- abm_go(
  abm_match(
    pair = "random",
    abm_rules(op ~ if_else(op * partner_op == -1, op, rep(op[sample.int(2L, 1L)], n())))
  )
)

sweep <- abm_run(
  world, go, ticks = 5000,
  params   = list(z = c(0.2, 0.4, 0.6, 0.8)),
  reps     = 400, seed = 1,
  measures = list(centre = ~mean(op == 0), left = ~mean(op == -1), right = ~mean(op == 1)),
  record   = "globals", until = ~mean(op == 0) %in% c(0, 1), progress = FALSE
)
```

`rep(op[sample.int(2L, 1L)], n())` is one draw for the pair, so both leave with the same opinion.

**Replication**

100 agents, 400 seeds; share of runs:

| z | all_centre | all_extreme | frozen |
|---:|---:|---:|---:|
| 0.2 | 0.172 | 0.085 | 0.743 |
| 0.4 | 0.392 | 0.155 | 0.452 |
| 0.6 | 0.610 | 0.175 | 0.215 |
| 0.8 | 0.807 | 0.138 | 0.055 |

Centrists against everybody else is a plain voter model, so `all_centre` should equal $z$, and does within sampling error. The rest of the runs mostly freeze.

![76. Three-State Constrained Voter](figures/ns-76-constrained-voter.png)

**Reproduce:** [`ns-76-constrained-voter.R`](scripts/ns-76-constrained-voter.R)

---

← [75. Assimilation and Contrast](ns-75-assimilation-contrast.md) · [all models](README.md) · [77. Language Death](ns-77-language-death.md) →
