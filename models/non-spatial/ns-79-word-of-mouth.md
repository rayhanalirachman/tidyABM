# 79. Talk of the Network: Word of Mouth (Goldenberg, Libai & Muller 2001)

**Concept**

- Setup: 3,000 consumers in circles of 20 with strong ties
- Go: an uninformed consumer hears of the product with probability $1 - (1 - \text{ad})(1 - \text{weak})^m (1 - \text{strong})^j$, with $j$ informed strong ties and $m$ informed people among those met at random
- Output: the period in which 16%, 50% and 95% of the consumers know

**Package**

```r
world <- abm_setup(
  agents  = abm_agents(n = 3000L, informed = FALSE, circle = ~rep(1:(n / 20), each = 20),
                       j = 0L, m = 0L),
  globals = list(ad = 0.005, strong = 0.04, weak = 0.01, met = 15L)
)

go <- abm_go(
  abm_rules(m ~ rbinom(n(), met, mean(informed))),
  abm_rules(j ~ sum(informed), .by = circle),
  abm_rules(informed ~ runif(n()) < 1 - (1 - ad) * (1 - weak)^m * (1 - strong)^j,
            when = !informed)
)

sweep <- abm_run(
  world, go, ticks = 300,
  params   = list(met = c(0L, 5L, 15L, 30L), ad = c(0.0005, 0.005)),
  reps     = 20, seed = 1,
  measures = list(share = ~mean(informed)),
  record   = "globals", until = ~mean(informed) >= 0.95, progress = FALSE
)
```

Strong ties are a grouped rule (`.by = circle`); meeting `met` random people is a binomial draw.

**Replication**

3,000 consumers, 20 seeds; `met` is the number of random people met per period:

| met | ad | t16 | t50 | t95 |
|---:|---:|---:|---:|---:|
| 0 | 5e-04 | 24.6 | 75.8 | 281.8 |
| 5 | 5e-04 | 13.8 | 19.0 | 26.2 |
| 15 | 5e-04 | 11.4 | 14.6 | 19.2 |
| 30 | 5e-04 | 9.9 | 12.6 | 15.9 |
| 0 | 5e-03 | 7.0 | 13.2 | 36.3 |
| 5 | 5e-03 | 6.8 | 10.9 | 17.8 |
| 15 | 5e-03 | 6.3 | 9.2 | 13.7 |
| 30 | 5e-03 | 5.8 | 8.0 | 11.3 |

Weak ties are a quarter as strong as the others, yet they decide how fast news leaves its circle. Without them and with little advertising it takes about 280 periods to inform 95%, and with five a period about 26. Advertising matters early and little once word of mouth runs.

![79. Word of Mouth](figures/ns-79-word-of-mouth.png)

**Reproduce:** [`ns-79-word-of-mouth.R`](scripts/ns-79-word-of-mouth.R)

---

← [78. Complex Contagion](ns-78-complex-contagion.md) · [all models](README.md) · [80. Influence Maximisation](ns-80-influence-maximisation.md) →
