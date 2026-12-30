# 75. Assimilation and Contrast (Jager & Amblard 2005)

**Concept**

- Setup: 200 attitudes drawn from $[-1, 1]$, with two thresholds $u$ and $t$ shared by all
- Go: random pairs meet; closer than $u$ they move together, further apart than $t$ they move away, in between nothing happens
- Output: the spread of attitudes, the share pushed to either end and the number of groups

**Package**

```r
world <- abm_setup(
  agents  = abm_agents(n = 200L, x = ~runif(n, -1, 1)),
  globals = list(u = 0.4, t = 1.2, mu = 0.1)
)

go <- abm_go(
  abm_match(
    pair = "random",
    abm_rules(x ~ case_when(
      abs(x - partner_x) < u ~ x + mu * (partner_x - x),
      abs(x - partner_x) > t ~ pmin(pmax(x - mu * (partner_x - x), -1), 1),
      .default = x
    ))
  )
)

sweep <- abm_run(
  world, go, ticks = 2000,
  params   = list(u = c(0.2, 0.4, 0.8, 1.2), t = c(1.2, 1.6, 2)),
  reps     = 20, seed = 1,
  measures = list(
    sd     = ~sd(x),
    ends   = ~mean(abs(x) > 0.95),
    groups = ~1 + sum(diff(sort(x)) > 0.1)
  ),
  record = "globals", progress = FALSE
)
```

The three reactions are three branches of one `case_when()`.

**Replication**

200 agents, $\mu = 0.1$, 2,000 ticks, 20 seeds; `ends` is the share beyond 0.95 in absolute value and groups are split by gaps over 0.1:

| u | t | sd | ends | groups |
|---:|---:|---:|---:|---:|
| 0.2 | 1.2 | 0.90 | 0.81 | 3.00 |
| 0.4 | 1.2 | 0.90 | 0.81 | 3.00 |
| 0.8 | 1.2 | 0.93 | 0.89 | 3.00 |
| 1.2 | 1.2 | 0.00 | 0.00 | 1.00 |
| 0.2 | 1.6 | 0.68 | 0.40 | 5.00 |
| 0.4 | 1.6 | 0.63 | 0.38 | 3.50 |
| 0.8 | 1.6 | 0.06 | 0.00 | 1.65 |
| 1.2 | 1.6 | 0.00 | 0.00 | 1.00 |
| 0.2 | 2.0 | 0.55 | 0.00 | 4.90 |
| 0.4 | 2.0 | 0.45 | 0.00 | 2.25 |
| 0.8 | 2.0 | 0.00 | 0.00 | 1.05 |
| 1.2 | 2.0 | 0.00 | 0.00 | 1.00 |

The three outcomes in the paper's title appear: uniformity when people assimilate over a wide range, pluriformity when both reactions are rare ($u$ small, $t = 2$), and bipolarization when contrast starts early. In the last case a small group is left in the middle, too far from either end to be drawn and too close to be repelled.

![75. Assimilation and Contrast](figures/ns-75-assimilation-contrast.png)

**Reproduce:** [`ns-75-assimilation-contrast.R`](scripts/ns-75-assimilation-contrast.R)

---

← [74. CODA Opinion Dynamics](ns-74-coda.md) · [all models](README.md) · [76. Three-State Constrained Voter](ns-76-constrained-voter.md) →
