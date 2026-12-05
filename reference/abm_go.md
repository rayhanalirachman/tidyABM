# Declare what happens each tick

`abm_go()` is the second of the three functions a model is made of –
[`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md),
then `abm_go()`, then
[`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md).
It is the behavioural block: an ordered sequence of typed steps replayed
once per tick. Steps are dispatched by *type and position*, not by
argument name, so a model with several phases is written flat and in
order:

## Usage

``` r
abm_go(...)
```

## Arguments

- ...:

  Step objects:
  [`abm_match()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_match.md),
  [`abm_rules()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_rules.md),
  [`abm_sequential()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_sequential.md),
  [`abm_neighbours()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_neighbours.md),
  [`abm_tell()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_tell.md),
  [`abm_global()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_global.md),
  [`abm_move()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_move.md),
  [`abm_link()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_link.md),
  [`abm_unlink()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_unlink.md),
  [`abm_draw()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_draw.md),
  [`abm_pairs()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_pairs.md),
  [`abm_birth()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_birth.md),
  [`abm_death()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_death.md)
  and
  [`abm_repeat()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_repeat.md).
  Every `abm_*()` function that is not
  [`abm_setup()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_setup.md),
  one of its specifications, or
  [`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md)
  is a step.

## Value

An `abm_go` object.

## Details

    abm_go(
      abm_match(pair = "random"), abm_rules(payoff ~ ...),    # phase 1: play
      abm_match(pair = "random"), abm_rules(strategy ~ ...)   # phase 2: imitate
    )

The sequence is validated once, here, rather than on every tick. Three
rules apply:

- it cannot be empty;

- no two bare
  [`abm_match()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_match.md)
  steps may sit next to each other, since the first would be discarded
  unused (scoped `abm_match(..., <steps>)` blocks may sit anywhere);

- it cannot end on a bare
  [`abm_match()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_match.md),
  for the same reason.

Plain lists of steps passed into `...` are spliced recursively, so
reusable step helpers can be included directly without
[`do.call()`](https://rdrr.io/r/base/do.call.html).

Everything else is allowed. In particular a model may use no matching at
all (El Farol, or a pure redistribution model), and several update steps
may follow a single match, the market model pairs once and then applies
separate rules to buyers and to sellers.

## Examples

``` r
# Every model is the same three parts: abm_setup(), abm_go(), abm_run().
rumour <- abm_setup(agents = abm_agents(
  n = 200, state = ~c("spreader", rep("ignorant", n - 1))))

go <- abm_go(
  abm_match(pair = "random"),
  abm_rules(state ~ ifelse(partner_state == "spreader", "spreader", state))
)

abm_run(rumour, go, ticks = 10, seed = 1)
#> <abm_result> 10 ticks, 200 distinct agents
#> 
#> $agents
#> # A tibble: 2,200 × 4
#>     tick   .id .group state   
#>    <int> <int> <chr>  <chr>   
#>  1     0     1 agents spreader
#>  2     0     2 agents ignorant
#>  3     0     3 agents ignorant
#>  4     0     4 agents ignorant
#>  5     0     5 agents ignorant
#>  6     0     6 agents ignorant
#>  7     0     7 agents ignorant
#>  8     0     8 agents ignorant
#>  9     0     9 agents ignorant
#> 10     0    10 agents ignorant
#> # ℹ 2,190 more rows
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
```
