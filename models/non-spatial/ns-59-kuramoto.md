# 59. Kuramoto Coupled Oscillators (Kuramoto 1975; Strogatz 2000)

**Concept**

- Setup: 500 phase oscillators with random initial phases $\theta_i \in [-\pi, \pi)$
  and Gaussian natural frequencies $\omega_i \sim \mathcal{N}(0, 1)$
- Go: each sub-step $\Delta t = 0.05$, `abm_global()` computes the complex mean
  field $R e^{i\psi} = \frac{1}{N}\sum_j e^{i\theta_j}$, and `abm_rules()`
  updates $\theta_i \leftarrow \theta_i + \Delta t(\omega_i + K R \sin(\psi - \theta_i))$
- Output: phase coherence $R$ across coupling $K \in [0.5, 3.5]$, reproducing
  the synchronization phase transition at the exact mean-field threshold
  $K_c = \sqrt{8/\pi} \approx 1.596$

**Package**

```r
osc <- abm_setup(
  agents  = abm_agents(n = 500L, theta = ~runif(n, -pi, pi), omega = ~rnorm(n, 0, 1)),
  globals = list(K = 2.0, step_dt = 0.05, cx = 0, cy = 0, R = 0, psi = 0)
)

go <- abm_go(
  abm_global(
    cx  ~ mean(cos(theta)),
    cy  ~ mean(sin(theta)),
    R   ~ sqrt(cx^2 + cy^2),
    psi ~ atan2(cy, cx)
  ),
  abm_rules(theta ~ theta + step_dt * (omega + K * R * sin(psi - theta)))
)

sweep <- abm_run(
  osc, go, ticks = 400,
  params   = list(K = c(0.5, 1.0, 1.5, 1.8, 2.2, 2.8, 3.5)),
  reps     = 3, seed = 1,
  measures = list(coherence = ~sqrt(mean(cos(theta))^2 + mean(sin(theta))^2)),
  record   = "globals"
)
```

*Two verbs (`abm_global()` + `abm_rules()`), 100% native Rust (0 fallbacks)
with exact `TIDYABM_ENGINE=both` parity.*

**Replication**

500 oscillators, $\omega_i \sim \mathcal{N}(0, 1)$, ticks 301–400, 3 seeds
($K_c = \sqrt{8/\pi} \approx 1.596$):

| $K$ | coherence $R$ |
|---:|---:|
| 0.5 | 0.062 |
| 1.0 | 0.055 |
| 1.5 | 0.148 |
| 1.8 | 0.442 |
| 2.2 | 0.803 |
| 2.8 | 0.908 |
| 3.5 | 0.949 |

![59. Kuramoto Coupled Oscillators](figures/ns-59-kuramoto.png)

**Reproduce:** [`ns-59-kuramoto.R`](scripts/ns-59-kuramoto.R)

---

← [58. Pólya Urn & Increasing Returns](ns-58-polya-urn.md) · [all models](README.md) · [60. Moran Evolutionary Process](ns-60-moran-process.md) →
