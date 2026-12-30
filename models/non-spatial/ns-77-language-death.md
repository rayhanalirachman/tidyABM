# 77. Language Death (Abrams & Strogatz 2003)

**Concept**

- Setup: 1,000 speakers, a share $x_0$ of language X, whose status is $s$
- Go: a Y speaker switches with probability $0.1\, x^a s$ and an X speaker with probability $0.1\, (1 - x)^a (1 - s)$, with $a = 1.31$
- Output: which language survives, against the tipping point $x^* = 1 / (1 + (s / (1 - s))^{1 / (a - 1)})$

**Package**

```r
world <- abm_setup(
  agents  = abm_agents(n = 1000L, speaks_x = ~seq_len(n) <= round(n * x0)),
  globals = list(s = 0.5, a = 1.31, rate = 0.1, x0 = 0.5, x = ~mean(speaks_x))
)

go <- abm_go(
  abm_rules(speaks_x ~ if_else(speaks_x,
                               runif(n()) >= rate * (1 - x)^a * (1 - s),
                               runif(n()) < rate * x^a * s)),
  abm_global(x ~ mean(speaks_x))
)

sweep <- abm_run(
  world, go, ticks = 3000,
  params = list(s = c(0.40, 0.45, 0.50, 0.55), x0 = seq(0.1, 0.9, 0.1)),
  reps   = 40, seed = 1,
  record = "globals", until = ~x %in% c(0, 1), progress = FALSE
)
```

The share `x` is a global, updated once at the end of the tick; at tick 0 a formula global computes it.

**Replication**

1,000 speakers, 40 seeds for each starting share from 0.1 to 0.9:

| s | tipping_point | lost_all_up_to | won_all_from |
|---:|---:|---:|---:|
| 0.40 | 0.787 | 0.7 | 0.9 |
| 0.45 | 0.656 | 0.5 | 0.8 |
| 0.50 | 0.500 | 0.4 | 0.6 |
| 0.55 | 0.344 | 0.2 | 0.4 |

The switch from losing every run to winning every run brackets the tipping point at each status. A slightly lower status is expensive: at $s = 0.4$ a language needs almost four fifths of the speakers to survive.

![77. Language Death](figures/ns-77-language-death.png)

**Reproduce:** [`ns-77-language-death.R`](scripts/ns-77-language-death.R)

---

← [76. Three-State Constrained Voter](ns-76-constrained-voter.md) · [all models](README.md) · [78. Complex Contagion](ns-78-complex-contagion.md) →
