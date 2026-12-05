#' @section Options:
#' `options(tidyABM.engine = )` (`"auto"`, `"r"`, `"rust"`, `"both"`),
#' `tidyABM.rng` (`"fast"`, `"r"`), `tidyABM.threads` (threads for the Rust
#' loop; default the number of cores, at most 8) and `tidyABM.cores` (cores for
#' a sweep) are described in [abm_run()].
#' @keywords internal
"_PACKAGE"

## usethis namespace: start
#' @importFrom rlang .data %||%
#' @importFrom stats runif rnorm rlnorm setNames
#' @importFrom utils combn
## usethis namespace: end
NULL
