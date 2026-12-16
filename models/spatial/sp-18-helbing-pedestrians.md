# 18. Social Force Pedestrians (Helbing & Molnár 1995; Helbing, Farkas & Vicsek 2000)

**Concept**

- Setup: 80 pedestrians in a 24×6 cylindrical corridor (`torus = c(TRUE, FALSE)` —
  periodic along $x$, hard walls at $y = 0$ and $y = 6$), half walking right
  ($\text{dir} = +1$) and half walking left ($\text{dir} = -1$)
- Go: each tick every pedestrian accelerates toward its desired velocity
  $(v_0 \cdot \text{dir}, 0)$ while repelling neighbours within $r_{\text{int}}$
  via an exponential social force $A e^{-d/B}$ and repelling the top/bottom walls
- Output: spontaneous lane formation — the share of same-direction neighbours in
  the same horizontal band ($|\Delta y| < 0.8$) rises from $0.50$ (no
  repulsion) to $0.83$ at $A = 1.5$ while maintaining $98\%$ flow efficiency

**Package**

```r
corridor <- abm_setup(
  agents = abm_agents(
    n         = 80L,
    dir       = ~rep(c(1, -1), length.out = n),
    vx        = 0, vy = 0,
    fx        = 0, fy = 0,
    same_lane = 0.5
  ),
  space   = abm_space(type = "continuous", dims = c(24, 6), torus = c(TRUE, FALSE)),
  globals = list(L = 24, H = 6, v0 = 0.6, tau = 0.5, A = 1.5, B = 0.8,
                 r_int = 2.5, step_dt = 0.25)
)

go <- abm_go(
  abm_neighbours(
    fx ~ sum(A * exp(-.dist / B) * (-.dx) / pmax(.dist, 0.1)),
    fy ~ sum(A * exp(-.dist / B) * (-.dy) / pmax(.dist, 0.1)),
    within = .id != own_.id & .dist <= r_int, .default = 0
  ),
  abm_neighbours(
    same_lane ~ mean(dir == own_dir),
    within = .id != own_.id & abs(.y - own_.y) < 0.8, .default = 0.5
  ),
  abm_rules(
    vx ~ vx + step_dt * ((v0 * dir - vx) / tau + fx),
    vy ~ vy + step_dt * (-vy / tau + fy +
                         A * exp(-.y / 0.4) - A * exp(-(H - .y) / 0.4))
  ),
  abm_move(to = offset(step_dt * vx, step_dt * vy))
)

sweep <- abm_run(
  corridor, go, ticks = 300,
  params   = list(A = c(0.0, 0.5, 1.5, 3.0)),
  reps     = 3, seed = 1,
  measures = list(
    lane_order = ~mean(same_lane),
    efficiency = ~mean(vx * dir) / v0
  ),
  record = "globals"
)
```

*Exercises per-axis periodic boundaries (`torus = c(TRUE, FALSE)`), which run
natively in Rust with zero fallbacks. As in Boids, signed periodic $x$-offsets
still need manual `if_else()` wrapping because `abm_neighbours()` exposes
`.dist` without `.dx` / `.dy`.*

**Replication**

80 counter-flowing pedestrians, 24×6 corridor, ticks 201–300, 3 seeds:

| $A$ | lane order | efficiency |
|---:|---:|---:|
| 0.0 | 0.500 | 1.000 |
| 0.5 | 0.699 | 0.996 |
| 1.5 | 0.833 | 0.984 |
| 3.0 | 0.680 | 0.902 |

![18. Social Force Pedestrians](figures/sp-18-helbing-pedestrians.png)

**Reproduce:** [`sp-18-helbing-pedestrians.R`](scripts/sp-18-helbing-pedestrians.R)

---

← [17. Boids Flocking](sp-17-boids.md) · [all spatial models](README.md) · [19. Gray–Scott Reaction–Diffusion](sp-19-gray-scott.md) →
