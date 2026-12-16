# 17. Boids Flocking (Reynolds 1987)

**Concept**

- Setup: 150 boids with random initial headings on a 20×20 continuous torus
- Go: each tick every boid computes three steering vectors from neighbours —
  alignment (mean velocity within $r_{\text{align}}$), cohesion (centre of mass
  within $r_{\text{align}}$), and separation (repulsion from neighbours within
  $r_{\text{sep}}$) — blends them, renormalises to constant speed, and moves
- Output: polarisation $\phi$ and crowding fraction across alignment and
  separation weights — alignment without separation collapses into a tight
  overlap, while separation keeps boids spaced apart

**Package**

```r
boids <- abm_setup(
  agents = abm_agents(
    n  = 150L,
    vx = ~runif(n, -1, 1),
    vy = ~runif(n, -1, 1),
    ax = 0, ay = 0,
    cx = 0, cy = 0,
    sx = 0, sy = 0
  ),
  space   = abm_space(type = "continuous", dims = c(20, 20), torus = TRUE),
  globals = list(r_align = 3.5, r_sep = 1.0,
                 w_align = 0.5, w_coh = 0.05, w_sep = 0.8, speed = 0.4)
)

go <- abm_go(
  abm_neighbours(
    ax ~ mean(vx), ay ~ mean(vy), cx ~ mean(.dx), cy ~ mean(.dy),
    within = .id != own_.id & .dist <= r_align, .default = 0
  ),
  abm_neighbours(
    sx ~ sum(-.dx), sy ~ sum(-.dy),
    within = .id != own_.id & .dist <= r_sep, .default = 0
  ),
  abm_rules(
    vx ~ vx + w_align * ax + w_coh * cx + w_sep * sx,
    vy ~ vy + w_align * ay + w_coh * cy + w_sep * sy
  ),
  abm_rules(
    vx ~ speed * vx / pmax(sqrt(vx^2 + vy^2), 1e-8),
    vy ~ speed * vy / pmax(sqrt(vx^2 + vy^2), 1e-8)
  ),
  abm_move(to = offset(vx, vy))
)

sweep <- abm_run(
  boids, go, ticks = 250,
  params   = list(w_align = c(0.0, 0.2, 0.5), w_sep = c(0.0, 0.8)),
  reps     = 3, seed = 1,
  measures = list(
    phi     = ~sqrt(mean(vx)^2 + mean(vy)^2) / speed,
    crowded = ~mean(sx != 0 | sy != 0)
  ),
  record = "globals"
)
```

*Exposes a clean ergonomics blindspot: `abm_neighbours()` provides scalar
torus distance `.dist`, but not signed torus displacement `.dx` / `.dy`, so
cohesion and separation have to hand-write nested `if_else()` wrap expressions.*

**Replication**

150 boids, 20×20 torus, $r_{\text{align}} = 3.5$, $r_{\text{sep}} = 1.0$,
ticks 201–250, 3 seeds:

| `w_align` | `w_sep` | $\phi$ | crowded |
|---:|---:|---:|---:|
| 0.0 | 0.0 | 0.083 | 0.738 |
| 0.2 | 0.0 | 0.995 | 0.998 |
| 0.5 | 0.0 | 1.000 | 1.000 |
| 0.0 | 0.8 | 0.044 | 0.472 |
| 0.2 | 0.8 | 0.058 | 0.478 |
| 0.5 | 0.8 | 0.528 | 0.415 |

![17. Reynolds Boids](figures/sp-17-boids.png)

**Reproduce:** [`sp-17-boids.R`](scripts/sp-17-boids.R)

---

← [16. Rock–Paper–Scissors Lattice](sp-16-rock-paper-scissors-lattice.md) · [all spatial models](README.md) · [18. Social Force Pedestrians](sp-18-helbing-pedestrians.md) →
