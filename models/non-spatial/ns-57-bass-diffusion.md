# 57. Bass Diffusion (Bass 1969)

**Concept**

- Setup: 2,000 potential adopters, none adopted yet, with external innovation
  rate $p$ and internal word-of-mouth imitation rate $q$
- Go: each sub-step $\Delta t = 0.2$, compute the current adopter share $F_t$;
  each non-adopter adopts with hazard $1 - e^{-\Delta t(p + q F_t)}$
- Output: agent-based S-curves across three imitation strengths compared against
  Bass's closed-form solution
  $F(t) = \frac{1 - e^{-(p+q)t}}{1 + (q/p)e^{-(p+q)t}}$ and peak adoption time
  $t^* = \frac{\ln(q/p)}{p+q}$

**Package**

```r
market <- abm_setup(
  agents  = abm_agents(n = 2000L, adopted = FALSE),
  globals = list(p_innov = 0.03, q_imit = 0.38, step_dt = 0.2, F_t = 0)
)

go <- abm_go(
  abm_global(F_t ~ mean(adopted)),
  abm_rules(
    adopted ~ TRUE,
    when = !adopted & runif(n()) < 1 - exp(-step_dt * (p_innov + q_imit * F_t))
  )
)

sweep <- abm_run(
  market, go, ticks = 125,
  params   = list(q_imit = c(0.15, 0.38, 0.60)),
  reps     = 20, seed = 1,
  measures = list(F_sim = ~mean(adopted)),
  record   = "globals"
)
```

*Two verbs — `abm_global()` for the adopter share and `abm_rules()` with a
`when` guard for the hazard draw — are the entire Bass (1969) model. Using a
small sub-step `step_dt = 0.2` keeps the discrete-time agent simulation tight
against the continuous ODE.*

**Replication**

2,000 agents, $p = 0.03$, $\Delta t = 0.2$, $t \in [0, 25]$, 20 seeds:

| $q$ | $t^*$ | $F_{\text{sim}}(10)$ | $F_{\text{exact}}(10)$ | max error |
|---:|---:|---:|---:|---:|
| 0.15 | 8.94 | 0.449 | 0.457 | 0.012 |
| 0.38 | 6.19 | 0.794 | 0.813 | 0.029 |
| 0.60 | 4.76 | 0.956 | 0.963 | 0.036 |

![57. Bass Diffusion](figures/ns-57-bass-diffusion.png)

**Reproduce:** [`ns-57-bass-diffusion.R`](scripts/ns-57-bass-diffusion.R)

---

← [56. Predator and prey without space](ns-56-predator-prey.md) · [all models](README.md) · [58. Pólya Urn & Increasing Returns](ns-58-polya-urn.md) →
