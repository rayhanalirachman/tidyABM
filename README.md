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

Wilensky and Rand's *Simple Economy*: 500 agents, and every tick anyone with
money gives $1 to someone else. Nobody is doing anything clever, and inequality
shows up anyway. Here the global `inequality` sets how unequal the start is: 0
gives everyone $100, and 1 draws starting money from an exponential, the
distribution the model drifts towards. The run sweeps it, five runs per value.

``` r
library(tidyABM)

# 1. The world. Every constant is a global, so steps can read it and abm_run() can sweep it.
economy <- abm_setup(
  agents  = abm_agents(n = 500, money = ~round((1 - inequality) * 100 + inequality * rexp(n, 1 / 100))),
  globals = list(inequality = 0)
)

# 2. The tick. Built-in steps only; conditions go in `when =`.
go <- abm_go(
  abm_match(pair = "random", role = list(giver = money > 0, receiver = TRUE)),
  abm_rules(money ~ money - 1, when = .role == "giver"),
  abm_rules(money ~ money + 1, when = .role == "receiver")
)

# 3. The run. One seed reproduces everything; keep only what you will analyse.
result <- abm_run(economy, go, ticks = 1000, seed = 1,
                  params   = list(inequality = c(0, 0.5, 1)), reps = 5,
                  record   = "final",
                  measures = list(spread = ~sd(money)))

final <- subset(result$model, tick %in% c(0, 1000))
aggregate(spread ~ inequality + tick, data = final, FUN = mean)
#>   inequality tick   spread
#> 1        0.0    0  0.00000
#> 2        0.5    0 48.62707
#> 3        1.0    0 99.83488
#> 4        0.0 1000 32.00963
#> 5        0.5 1000 56.96286
#> 6        1.0 1000 99.88224
```

An equal start spreads out slowly, by about the square root of the number of
ticks, while a start that is already exponential stays where it is: that is the
model's resting state.

A result holds two plain tibbles, so the analysis is ordinary dplyr and ggplot2:
`result$agents` has one row per agent per recorded tick, and `result$model` one
row per tick with every global and measure. Both start with `.run`, `.rep` and
the swept parameter. The network and relations at the end of the run are read
with `abm_edges()` and `abm_relations()`.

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
