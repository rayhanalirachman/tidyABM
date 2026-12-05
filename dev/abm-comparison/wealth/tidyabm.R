library(tidyABM)

# corpus model 01 (Simple Economy): random pairs; a coin flip picks a giver among the
# members with money, who hands one unit to the other
wealth_model <- function(seed, n) abm_setup(agents = abm_agents(n = n, money = 10), seed = seed)

go <- abm_go(
  abm_match(pair = "random", role = list(giver = money > 0, receiver = TRUE)),
  abm_rules(money ~ if_else(.role == "giver", money - 1, money + 1)))

source(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))), "..", "bench.R"))
run <- function(s, n) abm_run(wealth_model(s, n), go, ticks = 100, seed = s, record = "final", progress = FALSE)
bench("Wealth,small,tidyABM", function(s) run(s, 1000))
bench("Wealth,large,tidyABM", function(s) run(s, 10000))
