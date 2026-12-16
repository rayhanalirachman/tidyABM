# 65. Bush–Mosteller Learning in PD (Bush & Mosteller 1955; Macy & Flache 2002)

**Concept**

- Setup: 100 fixed dyads (`abm_network(type = "regular", degree = 1)`) playing
  an Iterated Prisoner's Dilemma ($R = 3, T = 4, P = 1, S = 0$), each starting
  with cooperation propensity $p_C = 0.5$
- Go: each tick both partners draw an action, collect payoffs via
  `abm_match(pair = "network", ...)`, compute stimulus
  $s = (\text{pay} - \text{asp}) / 3$, and update $p_C$ via the Bush–Mosteller
  reinforcement rule
- Output: cooperation share across aspiration levels $\text{asp} \in [0.5, 3.5]$
  — below $P = 1$ ($\text{asp} = 0.5$), mutual defection is satisfactory and
  locks in (`0.066`); above $P = 1$, aversive $DD$ drives cooperation up to
  `0.32–0.46`

**Package**

```r
dyads <- abm_setup(
  agents  = abm_agents(n = 200L, p_c = 0.5, act = FALSE, pay = 0, stim = 0),
  network = abm_network(type = "regular", degree = 1),
  globals = list(asp = 2.0, l_rate = 0.25)
)

go <- abm_go(
  abm_rules(act ~ runif(n()) < p_c),
  abm_match(
    pair = "network",
    abm_rules(
      pay ~ case_when(
        act & partner_act  ~ 3,
        act & !partner_act ~ 0,
        !act & partner_act ~ 4,
        TRUE               ~ 1
      )
    )
  ),
  abm_rules(stim ~ pmax(-1, pmin(1, (pay - asp) / 3))),
  abm_rules(
    p_c ~ case_when(
      act  & stim >= 0 ~ p_c + l_rate * stim * (1 - p_c),
      act  & stim <  0 ~ p_c + l_rate * stim * p_c,
      !act & stim >= 0 ~ p_c - l_rate * stim * p_c,
      TRUE             ~ p_c - l_rate * stim * (1 - p_c)
    )
  )
)

sweep <- abm_run(
  dyads, go, ticks = 300,
  params   = list(asp = c(0.5, 1.5, 2.0, 2.5, 3.5)),
  reps     = 5, seed = 1,
  measures = list(coop = ~mean(act), mean_pc = ~mean(p_c)),
  record   = "globals"
)
```

*Runs 100% natively in Rust (0 fallbacks) with exact `TIDYABM_ENGINE=both`
parity.*

**Replication**

100 fixed dyads, $R = 3, T = 4, P = 1, S = 0$, $l = 0.25$, ticks 201–300, 5 seeds:

| aspiration | cooperation | mean $p_C$ |
|---:|---:|---:|
| 0.5 | 0.066 | 0.066 |
| 1.5 | 0.321 | 0.322 |
| 2.0 | 0.378 | 0.381 |
| 2.5 | 0.408 | 0.408 |
| 3.5 | 0.456 | 0.455 |

![65. Bush–Mosteller learning in PD](figures/ns-65-reinforcement-pd.png)

**Reproduce:** [`ns-65-reinforcement-pd.R`](scripts/ns-65-reinforcement-pd.R)

---

← [64. Coevolutionary Voter Model](ns-64-coevolutionary-voter.md) · [all models](README.md) · [66. Yard-Sale Wealth Condensation](ns-66-yard-sale.md) →
