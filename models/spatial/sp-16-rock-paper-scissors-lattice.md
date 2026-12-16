# 16. Rock–Paper–Scissors Lattice (Kerr, Riley, Feldman & Bohannan 2002; Reichenbach, Mobilia & Frey 2007)

**Concept**

- Setup: a 30×30 von Neumann torus of 900 sites, each initialised uniformly as
  Rock (`R`), Paper (`P`), or Scissors (`S`)
- Go: each tick every site is paired with a random neighbour (`pair = "network"`)
  and invaded with probability $p_{\text{inv}} = 0.5$ whenever its partner beats
  it ($P \to R$, $S \to P$, $R \to S$)
- Output: contrasting local spatial interaction (`pair = "network"`) against
  well-mixed interaction (`pair = "random"`) — local space sustains all three
  species in self-organising chasing domains, whereas well-mixed populations
  oscillate to extinction

**Package**

```r
rps <- abm_setup(
  agents = abm_agents(state = ~sample(c("R", "P", "S"), n, replace = TRUE)),
  space  = abm_space(type = "grid", dims = c(30, 30), diagonals = FALSE, torus = TRUE),
  globals = list(p_inv = 0.5)
)

go_local <- abm_go(
  abm_match(
    pair = "network",
    abm_rules(
      state ~ case_when(
        state == "R" & partner_state == "P" ~ "P",
        state == "P" & partner_state == "S" ~ "S",
        state == "S" & partner_state == "R" ~ "R",
        TRUE ~ state
      ),
      when = !is.na(partner_state) & runif(n()) < p_inv
    )
  )
)

res_local <- abm_run(
  rps, go_local, ticks = 500, reps = 10, seed = 1,
  measures = list(R = ~mean(state == "R"), P = ~mean(state == "P"), S = ~mean(state == "S")),
  record = "globals"
)
```

*One scoped `abm_match(pair = "network", abm_rules(...))` step expresses the
entire cyclic lattice dynamics. Swapping `pair = "network"` for `pair = "random"`
switches from local spatial competition to well-mixed competition without
changing a single line of the invasion rule.*

**Replication**

Fraction of runs with all three species still coexisting at tick 500 (30×30
torus, $p_{\text{inv}} = 0.5$, 10 seeds):

| interaction | coexisting runs | total reps |
|---|---:|---:|
| local (lattice) | 10 | 10 |
| well-mixed | 0 | 10 |

![16. Rock–Paper–Scissors coexistence vs extinction](figures/sp-16-rock-paper-scissors-lattice.png)

On a larger 60×60 torus, the three species self-organise into chasing domains
whose boundaries constantly cycle around each other.

![16. Rock–Paper–Scissors lattice at tick 200](figures/sp-16-rock-paper-scissors-lattice-grid.png)

**Reproduce:** [`sp-16-rock-paper-scissors-lattice.R`](scripts/sp-16-rock-paper-scissors-lattice.R)

---

← [15. Nagel–Schreckenberg Traffic](sp-15-nagel-schreckenberg-traffic.md) · [all spatial models](README.md) · [17. Boids Flocking](sp-17-boids.md) →
