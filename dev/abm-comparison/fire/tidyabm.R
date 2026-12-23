library(tidyABM)

# Forest Fire percolation (Drossel & Schwabl 1992; Wilensky 1997)
# von Neumann-4 bounded grid, density 0.60, left-edge ignition, runs until out
fire_model <- function(seed, w) {
  abm_setup(
    agents  = abm_agents(state = ~if_else(runif(n) < tree_density, 1L, 0L)), # 0 empty, 1 tree, 2 burning, 3 burnt
    space   = abm_space(type = "grid", dims = c(w, w), diagonals = FALSE, torus = FALSE),
    globals = list(tree_density = 0.60),
    seed    = seed
  )
}

go <- abm_go(
  abm_rules(state ~ 2L, when = state == 1L & .x == 1L),
  abm_repeat(
    abm_neighbours(hot ~ any(state == 2L)),
    abm_rules(state ~ case_when(state == 2L         ~ 3L,
                                state == 1L & hot   ~ 2L,
                                TRUE                ~ state)),
    until = !any(state == 2L),
    max   = 400L)
)

source(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))), "..", "bench.R"))
run <- function(s, w) abm_run(fire_model(s, w), go, ticks = 1, seed = s, record = "final", progress = FALSE)
bench("Fire,small,tidyABM", function(s) run(s, 50))
bench("Fire,large,tidyABM", function(s) run(s, 100))
