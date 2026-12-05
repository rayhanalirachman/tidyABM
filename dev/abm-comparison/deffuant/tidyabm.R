library(tidyABM)

# corpus model 28 (Deffuant bounded confidence): random pairs; partners closer than
# `d` move `mu` of the way toward each other
deffuant_model <- function(seed, n, d = 0.3, mu = 0.5) {
  abm_setup(agents = abm_agents(n = n, opinion = ~runif(n)),
            globals = list(d = d, mu = mu), seed = seed)
}

go <- abm_go(
  abm_match(pair = "random"),
  abm_rules(opinion ~ if_else(abs(opinion - partner_opinion) < d,
                              opinion + mu * (partner_opinion - opinion), opinion)))

source(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))), "..", "bench.R"))
run <- function(s, n) abm_run(deffuant_model(s, n), go, ticks = 100, seed = s, record = "final", progress = FALSE)
bench("Deffuant,small,tidyABM", function(s) run(s, 1000))
bench("Deffuant,large,tidyABM", function(s) run(s, 10000))
