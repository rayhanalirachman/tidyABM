# 15. Nagel–Schreckenberg Traffic (Nagel & Schreckenberg 1992)

**Concept**

- Setup: $N$ cars placed at distinct integer cells on a 1-D periodic ring road
  of length $L = 200$, starting from rest ($v = 0$)
- Go: each tick every car computes the empty-cell gap to the car immediately
  ahead, accelerates by 1 up to $v_{\max} = 5$, brakes to `gap`, randomly slows
  by 1 with probability $p_{\text{slow}} = 0.3$, and advances by $v$ cells
- Output: the fundamental diagram of traffic flow $J = \rho \bar{v}$ against
  density $\rho = N / L$ — linear free flow at $\bar{v} \approx v_{\max} -
  p_{\text{slow}} = 4.7$, peaking around $\rho \approx 0.10\text{–}0.15$, then
  falling linearly as spontaneous phantom traffic jams form

**Package**

```r
road <- abm_setup(
  agents = abm_agents(
    n      = car_n,
    init_x = ~sample(seq(0, L - 1), n),
    placed = FALSE,
    v      = 0L,
    gap    = 0
  ),
  space   = abm_space(type = "continuous", dims = 200, torus = TRUE),
  globals = list(L = 200, car_n = 40L, v_max = 5L, p_slow = 0.3)
)

go <- abm_go(
  abm_move(to = offset(init_x - .x), when = !placed),
  abm_rules(placed ~ TRUE, when = !placed),
  abm_neighbours(
    gap ~ min(if_else(.x > own_.x, .x - own_.x, .x - own_.x + L)) - 1,
    within = .id != own_.id
  ),
  abm_rules(
    v ~ pmax(0L, pmin(pmin(v + 1L, v_max), as.integer(gap)) -
               as.integer(runif(n()) < p_slow))
  ),
  abm_move(to = offset(v))
)

sweep <- abm_run(
  road, go, ticks = 300,
  params   = list(car_n = c(10L, 20L, 30L, 40L, 60L, 80L, 100L, 140L)),
  reps     = 3, seed = 1,
  measures = list(mean_v = ~mean(v)),
  record   = "globals"
)
```

*First 1-D continuous-space model in the corpus. The first two guarded steps
snap cars onto distinct integer cells once at tick 1; thereafter
`abm_neighbours()` computes the forward ring distance to the nearest car ahead,
one `abm_rules()` line applies all three Nagel–Schreckenberg velocity rules,
and `abm_move(to = offset(v))` advances every car around the torus.*

**Replication**

Mean speed $\bar{v}$ and traffic flow $J = \rho \bar{v}$ over ticks 151–300
($L = 200$, $v_{\max} = 5$, $p_{\text{slow}} = 0.3$, 3 seeds):

| density ($\rho$) | mean $v$ | flow ($J$) |
|---:|---:|---:|
| 0.05 | 4.680 | 0.234 |
| 0.10 | 4.630 | 0.463 |
| 0.15 | 3.075 | 0.461 |
| 0.20 | 2.216 | 0.443 |
| 0.30 | 1.295 | 0.388 |
| 0.40 | 0.852 | 0.341 |
| 0.50 | 0.602 | 0.301 |
| 0.70 | 0.271 | 0.190 |

![15. Nagel–Schreckenberg Traffic](figures/sp-15-nagel-schreckenberg-traffic.png)

**Reproduce:** [`sp-15-nagel-schreckenberg-traffic.R`](scripts/sp-15-nagel-schreckenberg-traffic.R)

---

← [14. Vicsek Flocking](sp-14-vicsek-flocking.md) · [all spatial models](README.md) · [16. Rock–Paper–Scissors Lattice](sp-16-rock-paper-scissors-lattice.md) →
