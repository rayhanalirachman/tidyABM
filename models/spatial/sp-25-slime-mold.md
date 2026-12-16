# 25. Slime Mold Aggregation (Resnick 1994; Wilensky 1997)

**Concept**

- Setup: a 30×30 Moore torus of patches (`camp = 0`) and $N$ mobile amoeba
  cells
- Go: each tick cells deposit cAMP onto their current patch via
  `abm_tell(camp ~ 1.0, to = .cell, .resolve = "add")`, patches diffuse and
  evaporate cAMP, and cells move uphill toward higher cAMP with a small random
  wiggle
- Output: chemotactic clustering across cell densities $N \in \{50, 150, 300,
  500\}$ — peak cAMP and spatial variance rise sharply as cells self-organise
  into dense aggregates

**Package**

```r
slime <- abm_setup(
  agents = list(
    patches = abm_agents(camp = 0.0, camp_nbr = 0.0),
    cells   = abm_agents(n = n_cells)
  ),
  space   = abm_space(type = "grid", dims = c(30, 30), diagonals = TRUE,
                      torus = TRUE, on = "patches"),
  globals = list(n_cells = 300L, diff_rate = 0.5, evap = 0.90, wiggle = 0.3)
)

go <- abm_go(
  abm_tell(camp ~ 1.0, to = .cell, .resolve = "add", when = .group == "cells"),
  abm_neighbours(camp_nbr ~ mean(camp), .default = 0),
  abm_rules(camp ~ evap * ((1 - diff_rate) * camp + diff_rate * camp_nbr),
            when = .group == "patches"),
  abm_move(to = uphill(camp + runif(n(), 0, wiggle)), who = "cells")
)

sweep <- abm_run(
  slime, go, ticks = 150,
  params   = list(n_cells = c(50L, 150L, 300L, 500L)),
  reps     = 3, seed = 1,
  measures = list(
    max_camp = ~max(camp, na.rm = TRUE),
    sd_camp  = ~sd(camp, na.rm = TRUE)
  ),
  record = "globals"
)
```

*Surfaced an architectural blindspot: `abm_space()` is strictly either
`type = "grid"` or `type = "continuous"`, so NetLogo's classic hybrid geometry
(continuous-heading turtles sensing and depositing onto a discrete patch grid)
cannot be expressed directly; the lattice approximation above runs cleanly on
`type = "grid"` (`on = "patches"`).*

**Replication**

30×30 Moore torus, `diff_rate = 0.5`, `evap = 0.90`, `wiggle = 0.3`, ticks
101–150, 3 seeds:

| cells | peak cAMP | sd cAMP |
|---:|---:|---:|
| 50 | 5.51 | 0.49 |
| 150 | 10.77 | 1.16 |
| 300 | 21.17 | 2.09 |
| 500 | 28.56 | 2.83 |

![25. Slime mold aggregation](figures/sp-25-slime-mold.png)

**Reproduce:** [`sp-25-slime-mold.R`](scripts/sp-25-slime-mold.R)

---

← [24. 2-D Voter Model Coarsening](sp-24-voter-lattice.md) · [all spatial models](README.md) · [26. Lévy Flight Foraging](sp-26-levy-foraging.md) →
