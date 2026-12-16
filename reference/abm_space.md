# Declare a spatial geometry for a model

`abm_space()` separates spatial geometry from social/graph connections
([`abm_network()`](https://rayhanalirachman.github.io/tidyABM/reference/abm_network.md)),
so a model can have a discrete grid, a continuous 1-D or 2-D world, or
both a space and a network at the same time.

## Usage

``` r
abm_space(
  type = c("grid", "continuous"),
  dims,
  diagonals = NULL,
  torus = TRUE,
  on = NULL,
  patches = NULL
)
```

## Arguments

- type:

  `"grid"` for a discrete 1-D or 2-D lattice of cells, or `"continuous"`
  for a continuous 1-D or 2-D coordinate box `[0, dims)`.

- dims:

  Numeric vector of length 1 (1-D) or 2 (2-D). Positive whole numbers
  for `"grid"`, positive numbers for `"continuous"`.

- diagonals:

  For 2-D `"grid"` only: `TRUE` (default) for 8-neighbour Moore
  adjacency, `FALSE` for 4-neighbour von Neumann.

- torus:

  Whether boundaries wrap. A single logical (applied to all axes) or a
  logical vector of length `length(dims)` (per-axis wrapping).

- on:

  For `"grid"` only: optional name of an agent group to wire as patches.
  When omitted, a lone group without `n` is wired automatically; when
  every group specifies `n`, the grid is patchless (cells exist as
  coordinate/occupancy slots without a patch group). With `patches`, the
  name of the patch group (default `"patches"`).

- patches:

  For `"continuous"` only: optional number of patches along each axis,
  to lay a grid of patch agents under the continuous box. `diagonals`
  and `on` then apply to that grid.

## Value

An `abm_space` specification object.

## Examples

``` r
abm_space(type = "grid", dims = c(20, 20), diagonals = FALSE, torus = TRUE)
#> <abm_space> type "grid"
#> • dims = 20 x 20
#> • diagonals = FALSE
#> • torus = TRUE, TRUE
abm_space(type = "continuous", dims = c(100, 100), torus = c(TRUE, FALSE))
#> <abm_space> type "continuous"
#> • dims = 100 x 100
#> • torus = TRUE, FALSE
```
