library(tidyABM)

# corpus model 34 (epidem basic), well-mixed SIR: everyone meets one random other agent;
# S meeting I is infected with `inf_p`; I recovers with `rec_p` once sick longer than its
# own recovery time (~ N(avg, avg / 4), at least 1)
sir_model <- function(seed, n, inf_p = 0.4, rec_p = 0.5, avg_recovery = 30) {
  abm_setup(
    agents = abm_agents(n = n, state = ~if_else(seq_len(n) <= n %/% 100, "I", "S"), sick_for = 0,
                        recover_after = ~pmax(1, rnorm(n, avg_recovery, avg_recovery / 4))),
    globals = list(inf_p = inf_p, rec_p = rec_p), seed = seed)
}

go <- abm_go(
  abm_match(pair = "one_of"),
  abm_rules(state ~ if_else(state == "S" & partner_state == "I" & runif(n()) < inf_p, "I", state)),
  abm_rules(sick_for ~ sick_for + 1, when = state == "I"),
  abm_rules(state ~ if_else(state == "I" & sick_for > recover_after & runif(n()) < rec_p, "R", state)))

source(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))), "..", "bench.R"))
run <- function(s, n) abm_run(sir_model(s, n), go, ticks = 100, seed = s, record = "final", progress = FALSE)
bench("SIR,small,tidyABM", function(s) run(s, 1000))
bench("SIR,large,tidyABM", function(s) run(s, 10000))
