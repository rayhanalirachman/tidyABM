# 14. Vicsek Flocking (Vicsek, Czirók, Ben-Jacob, Cohen & Shochet 1995)

**Concept**

- Setup: 300 self-propelled particles on a 20×20 continuous torus, each with a
  random heading $\theta \in [-\pi, \pi)$
- Go: each particle sets its heading to the circular mean of all particles
  within radius $r$ (itself included) plus uniform angular noise in
  $[-\eta/2, \eta/2]$, then moves forward at constant speed $v$
- Output: a continuous order–disorder transition in the polarisation order
  parameter $\phi = \left|\frac{1}{N}\sum_i e^{i\theta_i}\right|$ as noise
  $\eta$ increases from near-alignment ($\phi \approx 1$) to disordered motion
  ($\phi \approx 0$)

**Package**

```r
flock <- abm_setup(
  agents = abm_agents(
    n     = 300L,
    theta = ~runif(n, -pi, pi),
    sx    = 0,
    sy    = 0
  ),
  space   = abm_space(type = "continuous", dims = c(20, 20), torus = TRUE),
  globals = list(r = 1.5, v = 0.3, eta = 0.5)
)

go <- abm_go(
  abm_neighbours(sx ~ sum(cos(theta)), sy ~ sum(sin(theta)),
                 within = .dist <= r, .default = 0),
  abm_rules(theta ~ atan2(sy + sin(theta), sx + cos(theta)) +
              runif(n(), -eta / 2, eta / 2)),
  abm_move(to = offset(v * cos(theta), v * sin(theta)))
)

sweep <- abm_run(
  flock, go, ticks = 200,
  params   = list(eta = c(0.1, 0.5, 1.0, 2.0, 3.0, 4.5)), reps = 3, seed = 1,
  measures = list(phi = ~sqrt(mean(cos(theta))^2 + mean(sin(theta))^2)),
  record   = "globals"
)
```

*First continuous-space model in the spatial corpus. Three verbs express the
entire Vicsek (1995) update: `abm_neighbours(within = .dist <= r)` accumulates
$\sum \cos\theta_j$ and $\sum \sin\theta_j$ over neighbours inside the
interaction radius on the torus, `abm_rules()` computes `atan2()` plus uniform
noise, and `abm_move(to = offset(v * cos(theta), v * sin(theta)))` advances
every particle with periodic wrap.*

**Replication**

Mean polarisation $\phi$ over ticks 151–200 (300 particles, $20 \times 20$
torus, $r = 1.5$, $v = 0.3$, 3 seeds):

| $\eta$ | $\phi$ |
|---:|---:|
| 0.1 | 0.988 |
| 0.5 | 0.956 |
| 1.0 | 0.873 |
| 2.0 | 0.698 |
| 3.0 | 0.278 |
| 4.5 | 0.071 |

![14. Vicsek Flocking](figures/sp-14-vicsek-flocking.png)

**Reproduce:** [`sp-14-vicsek-flocking.R`](scripts/sp-14-vicsek-flocking.R)

---

← [13. Rebellion](sp-13-rebellion.md) · [all spatial models](README.md) · [15. Nagel–Schreckenberg Traffic](sp-15-nagel-schreckenberg-traffic.md) →
