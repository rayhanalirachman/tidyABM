# 3. Forest Fire (Fire, NetLogo Models Library, Wilensky 1997)

**Concept**

- Setup: a 100×100 bounded grid, each cell a tree with probability *density*
- Go: light the left edge, then let the front spread to von Neumann neighbours
  until it goes out
- Output: a percolation transition — below a critical density the fire dies near
  the edge, above it the fire crosses the whole grid

**Package**

```r
forest <- function(density, w = 100, seed = 1) {
  abm_setup(
    agents = abm_agents(state = ~if_else(runif(n) < density, "tree", "empty")),
    space  = abm_space(type = "grid", dims = c(w, w),
                       diagonals = FALSE, torus = FALSE),
    seed = seed)
}

fire_go <- function(w = 100) abm_go(
  abm_rules(state ~ "burning", when = state == "tree" & .x == 1),
  abm_repeat(
    abm_neighbours(hot ~ any(state == "burning")),
    abm_rules(state ~ case_when(state == "burning"    ~ "burnt",
                                state == "tree" & hot ~ "burning",
                                TRUE                  ~ state)),
    until = !any(state == "burning"),
    max   = 4 * w)
)

result <- abm_run(forest(0.59), fire_go(), ticks = 1, seed = 1,
                  record = "final")
```

*L0. `diagonals = FALSE` is load-bearing rather than cosmetic: it is what puts
the transition at the square-lattice **site**-percolation threshold rather than
at the Moore one, which sits near 0.41.*

*Two things about the shape of this run. Ignition is its own `abm_rules()` step,
so the start pattern is one swappable line — `.x == 1` for the left edge,
`.x == 50 & .y == 50` for a centre point — and `.x` / `.y` are engine-owned
columns the grid constructor writes. And for a density study a run is an
**experiment**, not an animation, so the spread sits inside
`abm_repeat(until = !any(state == "burning"))` and the model runs for a single
tick: one run, one completed fire, stopping the moment the front goes out
instead of grinding through a fixed tick budget.*

**Replication**

Between density 0.50 and 0.60 the burned fraction goes 0.05 → 0.20 → 0.70, and
between 0.55 and 0.60 the proportion of fires that reach the far edge goes
0 → 1, bracketing the square-lattice site-percolation threshold
*p*<sub>c</sub> ≈ 0.5927.

![3. Forest Fire](figures/sp-03-fire.png)

![3. Two forests either side of the threshold](figures/sp-03-fire-lattice.png)

The density study wraps a whole fire in one tick with `abm_repeat()`. To watch
one spread, the same two steps are the tick instead and the ignition moves
into the setup; at density 0.65 the front takes about 200 ticks to cross the
100 columns, meandering through the gaps.

![3. The front crossing the grid at density 0.65](figures/sp-03-fire-strip.png)

**Reproduce:** [`sp-03-fire.R`](scripts/sp-03-fire.R) · **Watch:**
[`03-fire.html`](https://rayhanalirachman.github.io/tidyABM/viewers/03-fire.html), a 60×60 forest at density 0.63
until the fire is out (plays in the browser; see [the viewers](viewers.md))

---

← [2. Elementary 1-D CA](sp-02-ca1d.md) · [all spatial models](README.md) · [4. Schelling, with geography](sp-04-schelling.md) →
