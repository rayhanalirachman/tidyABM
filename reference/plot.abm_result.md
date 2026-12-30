# Plot what a run recorded, tick by tick

One panel for each global and measure in the result's `$model`, each on
its own scale, and one line for each run. When a sweep or `scenarios`
gave the runs different settings, the settings are told apart by colour.
The plot is an ordinary ggplot, so labels, scales and themes are added
to it as usual.

## Usage

``` r
# S3 method for class 'abm_result'
plot(x, y = NULL, ...)
```

## Arguments

- x:

  An `abm_result` from
  [`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md).

- y:

  Names of the columns of `$model` to draw, in order. By default, every
  number that changes in the course of a run.

- ...:

  Not used.

## Value

A ggplot object. Needs the ggplot2 package.

## See also

[`abm_plot_lattice()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_plot_lattice.md)
for the agents on a lattice.

## Examples

``` r
economy <- abm_setup(agents = abm_agents(n = 100, money = 100),
                     globals = list(gift = 1))
go <- abm_go(
  abm_match(pair = "random", role = list(giver = money > gift, receiver = TRUE)),
  abm_rules(money ~ if_else(.role == "giver", money - gift, money + gift)))
r <- abm_run(economy, go, ticks = 50, seed = 1, reps = 3,
             params = list(gift = c(1, 5)), measures = list(spread = ~sd(money)))
plot(r)
```
