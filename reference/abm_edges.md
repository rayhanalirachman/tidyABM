# The network at the end of a run

The network at the end of a run

## Usage

``` r
abm_edges(x)
```

## Arguments

- x:

  An `abm_result` from
  [`abm_run()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_run.md).

## Value

A tibble of `from`/`to` edges, or `NULL` if the model had no network.
With more than one run the edges of every run are stacked, preceded by
that run's `.run`, `.rep` and parameter columns.

## Examples

``` r
m <- abm_setup(agents = abm_agents(n = 10, x = 1),
               network = abm_network(type = "random", degree = 2))
go <- abm_go(abm_match(pair = "network"),
             abm_rules(x ~ partner_x))
r  <- abm_run(m, go, ticks = 2, seed = 1)
abm_edges(r)
#> # A tibble: 10 × 2
#>     from    to
#>    <int> <int>
#>  1     1     2
#>  2     1     7
#>  3     2     9
#>  4     3     5
#>  5     3     6
#>  6     4     6
#>  7     4     8
#>  8     5     8
#>  9     7    10
#> 10     9    10
```
