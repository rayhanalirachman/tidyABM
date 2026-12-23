library(tidyABM)

# Voter model on a ring lattice of degree 6 (Clifford & Sudbury 1973; Holley & Liggett 1975)
voter_model <- function(seed, n) {
  abm_setup(
    agents  = abm_agents(n = n, opinion = ~sample(c(0L, 1L), n, replace = TRUE)),
    network = abm_network(type = "ring", degree = 6),
    seed    = seed
  )
}

go <- abm_go(
  abm_match(pair = "network",
            abm_rules(opinion ~ partner_opinion))
)

source(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))), "..", "bench.R"))
run <- function(s, n) abm_run(voter_model(s, n), go, ticks = 100, seed = s, record = "final", progress = FALSE)
bench("Voter,small,tidyABM", function(s) run(s, 1000))
bench("Voter,large,tidyABM", function(s) run(s, 10000))
