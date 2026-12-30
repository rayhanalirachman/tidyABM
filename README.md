# tidyABM <a href="https://rayhanalirachman.github.io/tidyABM/"><img src="man/figures/logo.png" align="right" height="139" alt="tidyABM website" /></a>

<!-- badges: start -->
[![R-CMD-check](https://github.com/rayhanalirachman/tidyABM/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/rayhanalirachman/tidyABM/actions/workflows/R-CMD-check.yaml)
[![r-universe version](https://rayhanalirachman.r-universe.dev/tidyABM/badges/version)](https://rayhanalirachman.r-universe.dev/tidyABM)
[![r-universe status](https://rayhanalirachman.r-universe.dev/tidyABM/badges/checks)](https://rayhanalirachman.r-universe.dev/tidyABM)
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

Agent-based models, written as a specification rather than a loop.

tidyABM keeps NetLogo's `setup` / `go` division but replaces the imperative
`ask turtles` body with an ordered sequence of typed steps. Agents live in a
tibble, rules are dplyr-style formulas, and the output is tidy data.

## Installation

``` r
# prebuilt binaries, no Rust toolchain needed
install.packages("tidyABM", repos = c("https://rayhanalirachman.r-universe.dev",
                                       "https://cloud.r-project.org"))
```

Or from GitHub source:

``` r
# install.packages("pak")
pak::pak("rayhanalirachman/tidyABM")
```

Building from GitHub source needs Rust (cargo, rustc >= 1.81).

## Three parts

Every tidyABM model is the same three functions, written as three statements:

| part | function | what it holds |
|------|----------|---------------|
| 1. the world | `abm_setup()` | the agents, space, network, relations, and globals |
| 2. the tick  | `abm_go()`    | the ordered steps replayed once per tick |
| 3. the run   | `abm_run()`   | the two above, plus `ticks`, `until`, `seed` and `record` |

``` r
world  <- abm_setup(...)                                # 1
go     <- abm_go(...)                                   # 2
result <- abm_run(world, go, ticks = ..., seed = ...)   # 3
```

`abm_setup()` and `abm_go()` return objects, not arguments. Build each on its
own line and you can print it, check what it holds, and reuse it: one go block
run against several worlds, or one world run through several go blocks.

Everything else in the grammar sits inside one of the three. You hand
`abm_agents()` and `abm_network()` to `abm_setup()`. Every other `abm_*()`
function is a step inside `abm_go()`.

## A whole model

Wilensky and Rand's *Simple Economy*: 500 agents start with $100 each, and every
tick anyone with money gives $1 to someone else. Nobody is doing anything
clever, and inequality shows up anyway. The global `inequality` tracks it as the
standard deviation of wealth.

``` r
library(tidyABM)

# 1. The world: 500 agents with $100 each, and a global for inequality.
economy <- abm_setup(
  agents  = abm_agents(n = 500, money = 100),
  globals = list(inequality = 0)
)

# 2. The tick: givers pass $1 to receivers, then inequality is measured.
go <- abm_go(
  abm_match(pair = "random", role = list(giver = money > 0, receiver = TRUE)),
  abm_rules(money ~ money - 1, when = .role == "giver"),
  abm_rules(money ~ money + 1, when = .role == "receiver"),
  abm_global(inequality ~ sd(money))
)

# 3. The run: one seed reproduces it.
result <- abm_run(economy, go, ticks = 1000, seed = 1)

result$agents
#> # A tibble: 500,500 x 4
#>     tick   .id .group money
#>    <int> <int> <chr>  <dbl>
#>  1     0     1 agents   100
#>  2     0     2 agents   100
#>  3     0     3 agents   100
#> # i 500,497 more rows

result$model
#> # A tibble: 1,001 x 2
#>     tick inequality
#>    <int>      <dbl>
#>  1     0       0
#>  2     1       1.00
#>  3     2       1.40
#> # i 998 more rows
```

`plot(result)` draws `result$model` over the ticks, a panel for each global. A
result holds two plain tibbles, so any other analysis is ordinary dplyr and ggplot2.
`result$agents` has one row per agent per tick, and `result$model` one row per
tick with every global: here `inequality`, which climbs from 0 to about 32 by
tick 1,000. The network and relations at the end of the run are read with
`abm_edges()` and `abm_relations()`.

## Learn more

- [Get started](https://rayhanalirachman.github.io/tidyABM/articles/tidyABM.html):
  the walkthrough, which builds a single run of this model step by step and ends
  with the habits the code above follows.
- [The grammar on one page](https://rayhanalirachman.github.io/tidyABM/articles/grammar.html):
  every step, every name a rule can use, and the five things that trip people up.
- [Model gallery](https://rayhanalirachman.github.io/tidyABM/articles/models.html)
  and the [model corpus](https://github.com/rayhanalirachman/tidyABM/blob/main/models/README.md):
  classic models, each with the result it reproduces.
- [Engines and performance](https://rayhanalirachman.github.io/tidyABM/articles/engines.html):
  the Rust engine and when a step stays on R.

tidyABM is experimental: the API is still moving, so expect to edit code you
build on it now.
