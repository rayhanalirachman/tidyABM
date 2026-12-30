# 71. Relative Agreement and Extremism (Deffuant, Amblard, Weisbuch & Faure 2002)

**Concept**

- Setup: 200 opinions in $[-1, 1]$, each with an uncertainty; the share $p_e$ with the most extreme opinions is certain ($u_e = 0.1$), the rest start at $U$
- Go: random pairs meet; with $h$ the overlap of the two segments, a listener moves by $\mu\,(h / u_{\text{speaker}} - 1)$ of the gap, in opinion and in uncertainty, when $h > u_{\text{speaker}}$
- Output: the paper's indicator $y = p_+'^2 + p_-'^2$ over the initial moderates: 0 centre, 0.5 both extremes, 1 a single extreme

**Package**

```r
world <- abm_setup(
  agents  = abm_agents(
    n = 200L, x = ~runif(n, -1, 1),
    extremist = ~rank(x) <= n * pe / 2 | rank(x) > n * (1 - pe / 2),
    u = ~if_else(extremist, ue, U), h = 0
  ),
  globals = list(U = 0.4, pe = 0.2, ue = 0.1, mu = 0.5)
)

go <- abm_go(
  abm_match(
    pair = "random",
    abm_rules(h ~ pmin(x + u, partner_x + partner_u) - pmax(x - u, partner_x - partner_u)),
    abm_rules(
      x ~ x + mu * (h / partner_u - 1) * (partner_x - x),
      u ~ u + mu * (h / partner_u - 1) * (partner_u - u),
      when = h > partner_u
    )
  )
)

sweep <- abm_run(
  world, go, ticks = 400,
  params   = list(U = c(0.2, 0.4, 0.8, 1.2, 1.4, 2.0), pe = c(0.05, 0.1, 0.2)),
  reps     = 40, seed = 1,
  measures = list(p_plus  = ~mean(x[!extremist] > 0.7),
                  p_minus = ~mean(x[!extremist] < -0.7)),
  record = "globals", progress = FALSE
)
```

`x` and `u` move in one `abm_rules()` call, so both read the state before the meeting. Both members of a pair listen at once.

**Replication**

200 agents, $\mu = 0.5$, $u_e = 0.1$, 400 ticks, 40 seeds. `extreme` is the share of moderates that end beyond 0.7 in absolute value and `single` the share of runs with $y > 0.8$:

| U | pe | extreme | y | single |
|---:|---:|---:|---:|---:|
| 0.2 | 0.05 | 0.269 | 0.044 | 0.000 |
| 0.4 | 0.05 | 0.483 | 0.135 | 0.000 |
| 0.8 | 0.05 | 0.994 | 0.520 | 0.000 |
| 1.2 | 0.05 | 0.958 | 0.635 | 0.125 |
| 1.4 | 0.05 | 0.873 | 0.641 | 0.300 |
| 2.0 | 0.05 | 0.663 | 0.489 | 0.350 |
| 0.2 | 0.10 | 0.222 | 0.029 | 0.000 |
| 0.4 | 0.10 | 0.457 | 0.115 | 0.000 |
| 0.8 | 0.10 | 0.979 | 0.491 | 0.000 |
| 1.2 | 0.10 | 0.995 | 0.523 | 0.000 |
| 1.4 | 0.10 | 0.994 | 0.516 | 0.000 |
| 2.0 | 0.10 | 0.990 | 0.512 | 0.000 |
| 0.2 | 0.20 | 0.203 | 0.027 | 0.000 |
| 0.4 | 0.20 | 0.428 | 0.099 | 0.000 |
| 0.8 | 0.20 | 0.976 | 0.486 | 0.000 |
| 1.2 | 0.20 | 0.995 | 0.503 | 0.000 |
| 1.4 | 0.20 | 0.997 | 0.507 | 0.000 |
| 2.0 | 0.20 | 0.998 | 0.504 | 0.000 |

The three outcomes of the paper are there: the centre holds at low $U$, both extremes win at $U = 1.2$ (the paper's example has $y = 0.49$), and with few extremists and high $U$ the same settings give a single extreme in one seed and the centre in the next.

**Two differences from the paper.** Its example at $p_e = 0.2$, $U = 0.4$ turns 4% of the moderates into extremists and ours turns far more; the paper does not say how extreme counts, and 0.7 is our choice. Its single-extreme example has $p_e = 0.1$, where we find none, only at $p_e = 0.05$. A separate plain-R version of the published equations, updating one pair at a time, gives the same results as this model on both points.

![71. Relative Agreement and Extremism](figures/ns-71-relative-agreement.png)

**Reproduce:** [`ns-71-relative-agreement.R`](scripts/ns-71-relative-agreement.R)

---

← [70. Friedkin–Johnsen Influence](ns-70-friedkin-johnsen.md) · [all models](README.md) · [72. Nonlinear q-Voter Model](ns-72-q-voter.md) →
