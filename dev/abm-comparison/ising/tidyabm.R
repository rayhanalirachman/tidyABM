library(tidyABM)

# 2D Ising model (Ising 1925; Metropolis et al. 1953) -- checkerboard Metropolis
# on a von Neumann-4 torus at T_c = 2.27 (matching tidyABM corpus sp-10-ising.R)
ising_model <- function(seed, side) {
  abm_setup(
    agents  = abm_agents(spin = ~rep(1L, n), black = ~(.x + .y) %% 2 == 0),
    space   = abm_space(type = "grid", dims = c(side, side), diagonals = FALSE, torus = TRUE),
    globals = list(temp = 2.27),
    seed    = seed
  )
}

sweep_sub <- function(side) list(
  abm_neighbours(nbr ~ sum(spin)),
  abm_rules(spin ~ {
    Ediff  <- 2 * spin * nbr
    accept <- (Ediff <= 0) | (runif(n()) < exp(-Ediff / temp))
    if_else(black == side & accept, -spin, spin)
  })
)
go <- abm_go(sweep_sub(TRUE), sweep_sub(FALSE))

source(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))), "..", "bench.R"))
run <- function(s, side, ticks) abm_run(ising_model(s, side), go, ticks = ticks, seed = s, record = "final", progress = FALSE)
bench("Ising,small,tidyABM", function(s) run(s, 30, 100))
bench("Ising,large,tidyABM", function(s) run(s, 60, 200))
