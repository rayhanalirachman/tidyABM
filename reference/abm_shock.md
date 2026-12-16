# Change globals from one tick to another

`abm_shock()` describes a change to the model's globals partway through
a run, the way `sfcr::sfcr_shock()` does for a stock-flow consistent
model. It is not a step: it goes into
[`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md)'s
`scenarios`, so the model in
[`abm_go()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_go.md)
stays the same in every scenario and only the experiment changes.

## Usage

``` r
abm_shock(..., start, end = Inf)
```

## Arguments

- ...:

  Two-sided formulas, `global ~ value`. Each left-hand side must be a
  global of the model.

- start:

  The first tick the shock applies to, a whole number of at least 1.

- end:

  The last tick it applies to: a whole number, at least `start`, or
  `Inf` (the default) to keep it to the end of the run.

## Value

An `abm_shock`, to put in
[`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md)'s
`scenarios`.

## Details

Each formula `global ~ value` sets that global at the start of every
tick from `start` to `end`, before the first step of
[`abm_go()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_go.md)
runs. `value` is evaluated then, every tick of the window, like the
right-hand side of an
[`abm_global()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_global.md)
rule, so it can read globals and `.tick`. Write the new level, `G ~ 25`
or `G ~ G0 * 1.25`; `G ~ G * 1.25` would compound every tick. At tick
`end + 1` the global goes back to the value it had at the start of tick
`start`. With `end = Inf` (the default) the change lasts to the end of
the run.

A shock is meant for a global the model reads but does not write, such
as a policy switch or a parameter. A step that writes the same global
overwrites the shock within that tick.

## See also

[`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md)
for `scenarios`.

## Examples

``` r
economy <- abm_setup(agents = abm_agents(n = 50, money = 100),
                     globals = list(tax = 0))
go <- abm_go(abm_rules(money ~ money * (1 - tax) + runif(n())))
res <- abm_run(economy, go, ticks = 20, reps = 5, seed = 1,
               measures = list(total = ~sum(money)),
               scenarios = list(
                 baseline = NULL,
                 tax      = abm_shock(tax ~ 0.1, start = 10),
                 pulse    = abm_shock(tax ~ 0.1, start = 10, end = 12)))
res$model
#> # A tibble: 315 × 6
#>    .scenario  .run  .rep  tick   tax total
#>    <chr>     <int> <int> <int> <dbl> <dbl>
#>  1 baseline      1     1     0     0 5000 
#>  2 baseline      1     1     1     0 5030.
#>  3 baseline      1     1     2     0 5055.
#>  4 baseline      1     1     3     0 5080.
#>  5 baseline      1     1     4     0 5101.
#>  6 baseline      1     1     5     0 5124.
#>  7 baseline      1     1     6     0 5152.
#>  8 baseline      1     1     7     0 5178.
#>  9 baseline      1     1     8     0 5203.
#> 10 baseline      1     1     9     0 5226.
#> # ℹ 305 more rows
```
