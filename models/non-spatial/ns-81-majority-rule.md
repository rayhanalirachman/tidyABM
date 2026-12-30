# 81. Majority Rule in Groups of Three (Krapivsky & Redner 2003)

**Concept**

- Setup: a well-mixed population with two opinions
- Go: it splits into random groups of three and each group takes its majority opinion
- Output: ticks to consensus across population size, and how often a 45% minority wins

**Package**

```r
world <- abm_setup(
  agents  = abm_agents(n = size, op = ~sample(rep(1:0, c(round(n * x0), n - round(n * x0))))),
  globals = list(size = 300L, x0 = 0.5)
)

go <- abm_go(
  abm_match(
    pair = "random", size = 3,
    abm_rules(op ~ as.integer(sum(op) >= 2L))
  )
)

sweep <- abm_run(
  world, go, ticks = 500,
  params   = list(size = c(30L, 120L, 480L, 1920L, 7680L), x0 = c(0.45, 0.5)),
  reps     = 200, seed = 1,
  measures = list(share = ~mean(op)),
  record   = "globals", until = ~mean(op) %in% c(0, 1), progress = FALSE
)
```

*One match and one rule. Galam's model ([67](ns-67-galam-majority.md)) has groups of four with a rule for ties, and that rule is what lets a minority win there. The paper updates one group at a time, here all groups move at once.*

**Replication**

Groups of three, 200 seeds; `added` is the extra time for four times the agents:

| size | ticks | added | minority_wins |
|---:|---:|---:|---:|
| 30 | 7.22 | NA | 0.29 |
| 120 | 9.99 | 2.77 | 0.05 |
| 480 | 12.20 | 2.21 | 0.00 |
| 1920 | 14.54 | 2.33 | 0.00 |
| 7680 | 16.32 | 1.78 | 0.00 |

Four times the agents add about two ticks each time, so consensus time grows with the logarithm of the population. The minority wins only in small populations, by chance.

![81. Majority Rule in Groups of Three](figures/ns-81-majority-rule.png)

**Reproduce:** [`ns-81-majority-rule.R`](scripts/ns-81-majority-rule.R)

---

← [80. Influence Maximisation](ns-80-influence-maximisation.md) · [all models](README.md) · [82. Epistemic Networks](ns-82-epistemic-networks.md) →
