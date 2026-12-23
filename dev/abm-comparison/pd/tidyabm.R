library(tidyABM)

# Spatial Prisoner's Dilemma (Nowak & May 1992, Nature 359, 826-829)
# Moore-8 torus, T = 1.85, R = 1, P = 0, S = 0; each site plays its 8 neighbours + self,
# then copies the strategy of the highest-payoff neighbour (including self).
pd_model <- function(seed, side) {
  abm_setup(
    agents  = abm_agents(coop = ~as.integer(runif(n) < 0.5), payoff = 0.0),
    space   = abm_space(type = "grid", dims = c(side, side), diagonals = TRUE, torus = TRUE),
    globals = list(b = 1.85),
    seed    = seed
  )
}

go <- abm_go(
  abm_neighbours(k_coop ~ sum(coop)),
  abm_rules(payoff ~ if_else(coop == 1L, k_coop + 1.0, b * k_coop)),
  abm_rules(pay_c ~ if_else(coop == 1L, payoff, -1.0),
            pay_d ~ if_else(coop == 0L, payoff, -1.0)),
  abm_neighbours(best_c ~ max(pay_c), best_d ~ max(pay_d)),
  abm_rules(
    best_c ~ pmax(best_c, pay_c),
    best_d ~ pmax(best_d, pay_d)
  ),
  abm_rules(coop ~ if_else(best_c > best_d, 1L, if_else(best_d > best_c, 0L, coop)))
)

source(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))), "..", "bench.R"))
run <- function(s, side, ticks) abm_run(pd_model(s, side), go, ticks = ticks, seed = s, record = "final", progress = FALSE)
bench("SpatialPD,small,tidyABM", function(s) run(s, 30, 100))
bench("SpatialPD,large,tidyABM", function(s) run(s, 60, 200))
