# Declare a group of agents

`abm_agents()` describes one homogeneous group of agents: how many there
are and what columns they start with. It is a *specification*, not a
population, nothing is created until the spec is passed to
[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md),
which is where a model's first part is declared.

## Usage

``` r
abm_agents(n = NULL, ..., at = NULL)
```

## Arguments

- n:

  Number of agents in this group. A single positive integer, or a global
  named inside the
  [`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
  call (when no R variable has that name). Optional, and ignored, for
  the group a grid
  [`abm_space()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_space.md)
  is wired to, which inherits `prod(dims)` instead.

- ...:

  Named column specifications. Each is either a plain value (which is
  recycled) or a one-sided formula (which is evaluated once, per group).
  Names beginning with `.` or `cell_` are reserved for the package.

- at:

  Where in space this group starts. On a grid: `"unique"` for random
  distinct cells, or a one-sided formula returning cell ids (sees `n`,
  [`n()`](https://dplyr.tidyverse.org/reference/context.html), `dims`,
  this group's columns, and wired patch columns). On a continuous space:
  a one-sided formula returning `.x` (1-D) or `list(x = ~..., y = ~...)`
  (2-D). Defaults to uniform random placement.

## Value

An `abm_agents` specification object.

## Details

Column values follow one rule:

- a plain value (`money = 100`) is recycled across every agent;

- a one-sided formula (`money = ~runif(n, 0, 50)`) is evaluated **once**
  and must return either a length-`n` vector or a length-1 value to
  recycle.

Formulas are evaluated in order, and each one can see `n` (or
[`n()`](https://dplyr.tidyverse.org/reference/context.html)) as well as
any column defined before it, so
`abm_agents(n = 200, wtp = ~rnorm(n, 50, 10), offer = ~wtp * 0.8)` works
as written.

Formulas, `at` included, can also read the plain values in
[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)'s
`globals`: `money = ~runif(n, 0, max_money)` with
`globals = list(max_money = 50)`. A column of the same name wins over a
global, and a global wins over an R variable of the same name. A global
that is itself a formula is computed from the finished population, so no
column can read it. Written inside the
[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
call, the plain values and `n` can read a global too
(`abm_agents(n = N, money = max_money)`), which is what lets
[`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md)'s
`params` sweep them. There an R variable of the same name wins, as it
always has, and a global is read only when there is none. A spec built
ahead of
[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md)
cannot read one, since R evaluates it before the model exists.

## In space

When the model has a spatial geometry (see
[`abm_space()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_space.md)),
a grid-wired patch group **omits `n`** and inherits `prod(dims)`. Mobile
groups get `.cell` (and `.x` / `.y`) on grids, or float `.x` / `.y` on
continuous spaces, placed uniformly at random unless `at` says
otherwise.

## Examples

``` r
abm_agents(n = 500, money = 100)
#> <abm_agents> 500 agents
#> • money = `100`

# A spec is not a population: hand it to abm_setup(), the first of the
# three parts a model is made of.
economy <- abm_setup(agents = abm_agents(n = 500, money = 100))

go <- abm_go(
  abm_match(pair = "random", role = list(giver = money > 0, receiver = TRUE)),
  abm_rules(money ~ if_else(.role == "giver", money - 1, money + 1))
)

abm_run(economy, go, ticks = 10, seed = 1)
#> <abm_result> 10 ticks, 500 distinct agents
#> 
#> $agents
#> # A tibble: 5,500 × 4
#>     tick   .id .group money
#>    <int> <int> <chr>  <dbl>
#>  1     0     1 agents   100
#>  2     0     2 agents   100
#>  3     0     3 agents   100
#>  4     0     4 agents   100
#>  5     0     5 agents   100
#>  6     0     6 agents   100
#>  7     0     7 agents   100
#>  8     0     8 agents   100
#>  9     0     9 agents   100
#> 10     0    10 agents   100
#> # ℹ 5,490 more rows
#> 
#> $model
#> # A tibble: 11 × 1
#>     tick
#>    <int>
#>  1     0
#>  2     1
#>  3     2
#>  4     3
#>  5     4
#>  6     5
#>  7     6
#>  8     7
#>  9     8
#> 10     9
#> 11    10

# on a lattice: the wired group inherits its count, the mobile one is placed
abm_agents(alive = ~runif(n) < 0.1)
#> <abm_agents> grid-many agent
#> • alive = `~runif(n) < 0.1`
abm_agents(n = 100, energy = ~runif(n, 4, 8),
           at = ~sample(prod(dims), n, replace = TRUE))
#> <abm_agents> 100 agents
#> • at = `sample(prod(dims), n, replace = TRUE)`
#> • energy = `~runif(n, 4, 8)`
```
