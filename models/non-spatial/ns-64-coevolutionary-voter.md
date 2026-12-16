# 64. Coevolutionary Voter Model (Holme & Newman 2006)

**Concept**

- Setup: 120 agents on a Poisson random network (mean degree 4), each assigned
  one of 10 initial opinions
- Go: each tick every agent interacts with a random neighbour; on disagreement,
  with probability $\phi$ it breaks the edge (`abm_unlink()`) and rewires to a
  random same-opinion agent (`abm_link()`), otherwise it copies the neighbour's
  opinion
- Output: surviving opinions and network homophily across $\phi \in [0, 0.95]$ —
  low $\phi$ drives consensus while high $\phi$ fragments the network into
  100% homophilous echo chambers preserving all 10 opinions

**Package**

```r
hn <- abm_setup(
  agents  = abm_agents(n = 120L, op = ~sample.int(10L, n, replace = TRUE),
                       u = 0, rewire = FALSE, homophily = 0),
  network = abm_network(type = "poisson", degree = 4),
  globals = list(phi = 0.5)
)

go <- abm_go(
  abm_rules(rewire ~ FALSE, u ~ runif(n())),
  abm_match(
    pair = "network",
    abm_rules(
      rewire ~ (!is.na(partner_op) & op != partner_op & u < phi),
      op     ~ if_else(!is.na(partner_op) & op != partner_op & u >= phi,
                       partner_op, op)
    ),
    abm_unlink(when = rewire)
  ),
  abm_match(
    pair = "one_of", eligible = rewire, among = op == own_op & .id != own_.id,
    abm_link(when = rewire & !is.na(.partner))
  ),
  abm_neighbours(homophily ~ mean(op == own_op), .default = 1)
)

sweep <- abm_run(
  hn, go, ticks = 120,
  params   = list(phi = c(0.0, 0.2, 0.5, 0.8, 0.95)),
  reps     = 5, seed = 1,
  measures = list(
    n_ops     = ~length(unique(op)),
    homophily = ~mean(homophily)
  ),
  record = "globals"
)
```

*Exposes a Rust matcher blindspot: `abm_unlink()` inside `abm_match(pair =
"network")` runs natively in Rust, but `abm_match(pair = "one_of", among =
op == own_op & .id != own_.id, abm_link(...))` falls back to R every tick
because `own_<col>` predicates inside `among =` are not yet compiled to Rust
(still passes `TIDYABM_ENGINE=both`).*

**Replication**

120 agents, Poisson degree 4, 10 initial opinions, tick 120, 5 seeds:

| $\phi$ | surviving opinions | homophily |
|---:|---:|---:|
| 0.00 | 3.8 | 0.590 |
| 0.20 | 5.0 | 0.835 |
| 0.50 | 8.2 | 1.000 |
| 0.80 | 9.8 | 1.000 |
| 0.95 | 10.0 | 1.000 |

![64. Holme–Newman coevolutionary voter model](figures/ns-64-coevolutionary-voter.png)

**Reproduce:** [`ns-64-coevolutionary-voter.R`](scripts/ns-64-coevolutionary-voter.R)

---

← [63. Scale-Free Epidemic Threshold](ns-63-epidemic-scale-free.md) · [all models](README.md) · [65. Bush–Mosteller Learning in PD](ns-65-reinforcement-pd.md) →
