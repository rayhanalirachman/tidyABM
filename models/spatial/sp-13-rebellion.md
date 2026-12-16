# 13. Rebellion (Rebellion, NetLogo Models Library, Wilensky 2004, after Epstein 2002)

**Concept**

- Setup: a 22×22 torus of bare slots, 339 people with a private hardship and
  risk aversion, and 19 cops
- Go: everyone moves to a random empty neighbouring cell; a person turns active
  when perceived hardship beats the perceived risk of arrest, counted over
  everyone within vision; a cop arrests one active person it can see and jails
  them for a random term
- Output: punctuated equilibrium — long quiet stretches broken by short bursts —
  and a legitimacy threshold below which the quiet stops coming back

**Package**

```r
rebel <- abm_setup(
  agents = list(
    patches = abm_agents(z = 0),
    people  = abm_agents(n = 339, risk = ~runif(n),
                         hardship = ~runif(n), active = FALSE, jail = 0L),
    cops    = abm_agents(n = 19)),
  space = abm_space(type = "grid", dims = c(22, 22), on = "patches",
                    torus = TRUE),
  globals = list(legitimacy = 0.82, threshold = 0.1, vision = 3, max_jail = 30),
  seed = 1)

go <- abm_go(
  abm_move(to = "random_empty_neighbour",
           who = c("people", "cops"),
           when = .group == "cops" | jail == 0L),
  abm_neighbours(
    C ~ sum(.group == "cops"),
    A ~ 1 + sum(.group == "people" & active),
    within = .group != "patches" & .id != own_.id & .dist <= vision),
  abm_rules(active ~ jail == 0L &
      (hardship * (1 - legitimacy) - risk * (1 - exp(-2.3 * C / A)) > threshold)),
  abm_match(
    pair = "one_of", eligible = .group == "cops",
    among = .group == "people" & active,
    abm_tell(active ~ FALSE, jail ~ sample.int(max_jail, 1L), to = .partner,
             when = .group == "cops" & !is.na(.partner))
  ),
  abm_rules(jail ~ pmax(0L, jail - 1L))
)

result <- abm_run(rebel, go, ticks = 200, seed = 1, record = "globals",
                  measures = list(n_active = ~sum(active, na.rm = TRUE),
                                  n_jail   = ~sum(jail > 0, na.rm = TRUE)))
```

*L2+, and a canonical social-science model landing in the same bucket as
Wolf–Sheep is the useful signal: the L2 bundle is not biology-specific.
`abm_move(to = "random_empty_neighbour", when = ...)` keeps jailed citizens in
place while free agents move, and the arrest uses a scoped
`abm_match(pair = "one_of", among = ..., abm_tell(...))`.*

*The vision count uses torus-aware `.dist <= vision` inside
`abm_neighbours(within = ...)`, which is AST-recognised and resolved via spatial
cell bucketing rather than an $O(N^2)$ pair scan.*

**Replication**

Quiet ticks — those with two or fewer rebels active — go 100% → 92% → 56% as
legitimacy falls 0.88 → 0.82 → 0.70. High legitimacy gives long quiet stretches
broken by short bursts; lowering it past a threshold flips the system to
sustained rebellion.

![13. Rebellion](figures/sp-13-rebellion.png)

On the grid, a burst is a cluster: citizens turn active where the ratio of
cops to active neighbours within their vision is lowest, the cops arrest one
each per tick, and the jailed (grey) sit out up to 30 ticks while the rest go
quiet again.

![13. A burst on the lattice](figures/sp-13-rebellion-lattice.png)

**Reproduce:** [`sp-13-rebellion.R`](scripts/sp-13-rebellion.R) · **Watch:**
[`13-rebellion.html`](https://rayhanalirachman.github.io/tidyABM/viewers/13-rebellion.html), legitimacy 0.82 for
150 ticks, every tick (plays in the browser; see [the viewers](viewers.md))

---

← [11. Daisyworld](sp-11-daisyworld.md) · [all spatial models](README.md) · [14. Vicsek Flocking](sp-14-vicsek-flocking.md) →
