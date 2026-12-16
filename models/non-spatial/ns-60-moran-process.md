# 60. Moran Evolutionary Process (Moran 1958; Nowak 2006)

**Concept**

- Setup: $N = 20$ individuals starting with 1 mutant of relative fitness $r$ and
  $N - 1$ residents of fitness 1
- Go: each tick one parent is drawn with probability proportional to fitness and
  its offspring replaces one uniformly random individual; stops at absorption
  (`until = ~all(mutant) | all(!mutant)`)
- Output: empirical fixation probability across 400 runs vs Moran's exact
  formula $\rho(r, N) = \frac{1 - 1/r}{1 - 1/r^N}$ (and $1/N = 0.05$ at $r = 1$)

**Package**

```r
pop <- abm_setup(
  agents  = abm_agents(n = 20L, mutant = ~c(TRUE, rep(FALSE, n - 1L))),
  globals = list(r_fit = 1.2, parent_mut = FALSE, victim = 1L)
)

go <- abm_go(
  abm_global(
    parent_mut ~ (runif(1) < (sum(mutant) * r_fit) / (sum(mutant) * r_fit + sum(!mutant))),
    victim     ~ sample.int(n(), 1L)
  ),
  abm_rules(mutant ~ parent_mut, when = .id == victim)
)

sweep <- abm_run(
  pop, go, ticks = 1000,
  until    = ~all(mutant) | all(!mutant),
  params   = list(r_fit = c(0.8, 1.0, 1.2, 1.5, 2.0)),
  reps     = 400, seed = 1,
  measures = list(fixed = ~all(mutant)),
  record   = "globals"
)
```

*Two-type fitness-proportional reproduction compiles to 0 R fallbacks via
`abm_global()` + `runif(1)`. Note a minor generalisation blindspot: for
arbitrary multi-type continuous fitness weights (`sample(type, 1, prob = fit)`),
weighted `sample()` with a `prob =` argument is not compiled natively in Rust.*

**Replication**

$N = 20$, 1 initial mutant, 400 seeds per fitness $r$:

| $r$ | simulated $\hat{\rho}$ | exact $\rho$ |
|---:|---:|---:|
| 0.8 | 0.000 | 0.003 |
| 1.0 | 0.060 | 0.050 |
| 1.2 | 0.180 | 0.171 |
| 1.5 | 0.300 | 0.333 |
| 2.0 | 0.495 | 0.500 |

![60. Moran Evolutionary Process](figures/ns-60-moran-process.png)

**Reproduce:** [`ns-60-moran-process.R`](scripts/ns-60-moran-process.R)

---

← [59. Kuramoto Coupled Oscillators](ns-59-kuramoto.md) · [all models](README.md) · [61. Altruistic Punishment in Public Goods](ns-61-altruistic-punishment.md) →
