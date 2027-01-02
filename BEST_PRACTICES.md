# tidyABM Best Practices

Short guide to writing clear, reproducible, fast models in `tidyABM`.

## 1. Define `abm_setup()` and `abm_go()` once at top level

Build the model and tick schedule once, then reuse them across runs,
sweeps, and replicates. Do not rebuild
[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
or
[`abm_go()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_go.md)
inside loops or wrapper functions.

``` r

library(tidyABM)

world <- abm_setup(
  agents  = abm_agents(n = N, state = ~if_else(runif(n) < p0, 1L, 0L)),
  network = abm_network(type = "regular", degree = deg),
  globals = list(N = 200L, deg = 4L, p0 = 0.2, beta = 0.15)
)

go <- abm_go(
  abm_match(pair = "network",
    abm_rules(state ~ if_else(partner_state == 1L & runif(n()) < beta, 1L, state)))
)
```

## 2. Put every swept parameter in `globals =`

Anything you plan to sweep — including `n`, `degree`, `dims`, or network
`type` — belongs in `globals = list(...)` and is referenced by name in
[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md).

- Avoid naming globals after base R functions (e.g., use `tree_density`
  or `p_start`, not `density` or `start`).
- Hold a vector-valued global fixed during a sweep by wrapping it in
  `list(...)`.

## 3. Always scope `abm_match()` around its own steps

Pass the match’s dependent steps directly inside
`abm_match(..., <steps>)`. Avoid standing (unscoped) matches and
`.scope = "population"`.

``` r

# Good: match ends cleanly after its body
go <- abm_go(
  abm_match(pair = "random",
    abm_rules(payoff ~ if_else(coop & !partner_coop, -1, 1))),
  abm_rules(coop ~ sample(coop, n(), replace = TRUE))  # runs on whole population
)
```

## 4. Remember `abm_rules()` is simultaneous

Every rule in one
[`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md)
call reads the state at the **start** of the step. Use two consecutive
[`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md)
calls when the second rule must read what the first just wrote.

``` r
abm_rules(score ~ score + gain),
abm_rules(rank  ~ score / max(score))   # sees updated `score`
```

## 5. Use `abm_run(params =, reps =, seed =)` for experiments

Let
[`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md)
handle parameter grids, replicates, parallelism, and per-run
deterministic seeds instead of writing manual loops or `mclapply()`.

- Omit `seed` in
  [`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
  when you want fresh starting worlds per replicate; set `seed =` in
  [`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
  only when you want every run to share the exact same initial world.
- Always pass `seed =` to
  [`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md).
- Note that `params = list(a = ..., b = ...)` runs the Cartesian product
  of `a × b`.

``` r

res <- abm_run(
  world, go, ticks = 200,
  params   = list(beta = c(0.05, 0.15, 0.30)),
  reps     = 10,
  seed     = 1,
  measures = list(share = ~mean(state == 1L)),
  record   = "globals"
)
```

## 6. Record only what you need

The default `record = "all"` stores every agent at every tick. Prefer:

- `record = "globals"` + `measures = list(...)` for time-series
  summaries.
- `record = "final"` when you only need the end state.
- `record = k` (integer stride, e.g. `record = 10`) for snapshots or
  animations.
- `until = ~<condition>` to stop early once a run converges.

## 7. Prefer native primitives over R workarounds

- **Networks**: use `abm_network(type = "regular")`, `"poisson"`,
  `"scale_free"`, `"ring"`, `"complete"`, or `"manual"` (`"random"` is
  another name for `"regular"`).
- **Pairwise state**: use
  [`abm_relation()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_relation.md) +
  [`abm_link()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_link.md)
  /
  [`abm_unlink()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_unlink.md)
  instead of list columns of IDs.
- **No unnecessary custom R functions**: write model logic directly
  inside
  [`abm_go()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_go.md)
  using native steps
  ([`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md),
  [`abm_global()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_global.md),
  [`abm_match()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_match.md),
  [`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md),
  [`abm_tell()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_tell.md),
  [`abm_link()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_link.md))
  instead of custom R helper functions whenever possible. Reserve custom
  R helpers only for complex routines (e.g. matrix books or sequential
  market clearing) that cannot be expressed cleanly as native rules; if
  one is needed after a match, copy `partner_*` columns natively inside
  [`abm_match()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_match.md)
  and call the R helper once outside it with `when =`.

``` r
abm_rules(paired ~ FALSE),   # last tick's pairs are over
abm_match(pair = "network", eligible = runif(n()) < active,
  abm_rules(paired ~ TRUE, p_val ~ partner_val)),
abm_rules(choice ~ my_r_helper(val, p_val), when = paired)
```
