# 19. Gray–Scott Reaction–Diffusion (Gray & Scott 1984; Pearson 1993)

**Concept**

- Setup: a 50×50 von Neumann torus of chemical concentrations $(u, v) = (1, 0)$
  with a small central perturbation $(u, v) \approx (0.50, 0.25)$
- Go: each tick every cell computes its 4-neighbour mean via `abm_neighbours()`
  (giving the 5-point discrete Laplacian $4(\bar{u} - u)$) and updates $u, v$
  under the Gray–Scott kinetics $u_{t+1} = u + D_u \nabla^2 u - u v^2 + F(1 - u)$,
  $v_{t+1} = v + D_v \nabla^2 v + u v^2 - (F + k) v$
- Output: spatial heterogeneity $\text{sd}(v)$ across kill rates $k$ at fixed
  feed rate $F = 0.037$, capturing Pearson's pattern-forming band between
  uniform saturation ($k = 0.052$) and extinction ($k = 0.070$)

**Package**

```r
gs <- abm_setup(
  agents  = abm_agents(u = 1.0, v = 0.0, u_bar = 1.0, v_bar = 0.0, seeded = FALSE),
  space   = abm_space(type = "grid", dims = c(50, 50), diagonals = FALSE, torus = TRUE),
  globals = list(Du = 0.20, Dv = 0.10, F_rate = 0.037, k_rate = 0.060)
)

go <- abm_go(
  abm_rules(
    u ~ if_else(.x >= 22 & .x <= 28 & .y >= 22 & .y <= 28, 0.50, u),
    v ~ if_else(.x >= 22 & .x <= 28 & .y >= 22 & .y <= 28, 0.25 + runif(n(), 0, 0.05), v),
    seeded ~ TRUE,
    when = !seeded
  ),
  abm_neighbours(u_bar ~ mean(u), v_bar ~ mean(v)),
  abm_rules(
    u ~ pmin(1, pmax(0, u + Du * 4 * (u_bar - u) - u * v * v + F_rate * (1 - u))),
    v ~ pmin(1, pmax(0, v + Dv * 4 * (v_bar - v) + u * v * v - (F_rate + k_rate) * v))
  )
)

sweep <- abm_run(
  gs, go, ticks = 1500,
  params   = list(k_rate = c(0.052, 0.060, 0.064, 0.070)),
  seed     = 1,
  measures = list(mean_v = ~mean(v), sd_v = ~sd(v), max_v = ~max(v)),
  record   = "globals"
)
```

*Surfaced two small ergonomics blindspots: (1) `abm_agents()` cannot reference
grid coordinates `.x` / `.y` during `abm_setup()`, so spatial initial conditions
need a one-shot `when = !seeded` step in `abm_go()`; (2) `abm_neighbours(lu ~
4 * (mean(u) - own_u))` errors in R because `own_u` is replicated to neighbour
count inside `summarise()`, so the subtraction belongs in `abm_rules()`.*

**Replication**

50×50 von Neumann torus, $D_u = 0.20$, $D_v = 0.10$, $F = 0.037$, tick 1500:

| $k$ | mean $v$ | sd $v$ | max $v$ |
|---:|---:|---:|---:|
| 0.052 | 0.287 | 0.000 | 0.287 |
| 0.060 | 0.171 | 0.107 | 0.352 |
| 0.064 | 0.048 | 0.097 | 0.362 |
| 0.070 | 0.006 | 0.037 | 0.414 |

![19. Gray–Scott reaction–diffusion](figures/sp-19-gray-scott.png)

**Reproduce:** [`sp-19-gray-scott.R`](scripts/sp-19-gray-scott.R)

---

← [18. Social Force Pedestrians](sp-18-helbing-pedestrians.md) · [all spatial models](README.md) · [20. Bak–Tang–Wiesenfeld Sandpile](sp-20-sandpile.md) →
