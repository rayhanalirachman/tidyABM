library(tidyABM)

# Epstein (2002), "Modeling civil violence: An agent-based computational approach",
# PNAS 99(Suppl 3), 7243-7250 (matching tidyABM corpus sp-13-rebellion.R)
rebellion_model <- function(seed, side, vision) {
  abm_setup(
    agents = list(
      patches = abm_agents(z = 0),
      people  = abm_agents(n = round(side * side * 0.70), risk = ~runif(n),
                           hardship = ~runif(n), active = FALSE, jail = 0L),
      cops    = abm_agents(n = round(side * side * 0.04))
    ),
    space = abm_space(type = "grid", dims = c(side, side), on = "patches", torus = TRUE),
    globals = list(legitimacy = 0.82, threshold = 0.1, vision = vision, max_jail = 30L),
    seed = seed
  )
}

go <- abm_go(
  abm_move(to = "random_empty_neighbour",
           who = c("people", "cops"),
           when = .group == "cops" | jail == 0L),
  abm_neighbours(
    C ~ sum(.group == "cops"),
    A ~ 1 + sum(.group == "people" & active),
    within = .group != "patches" & .id != own_.id & .dist <= vision),
  abm_rules(active ~ jail == 0L &
      (hardship * (1 - legitimacy) - risk * (1 - exp(-2.3 * C / A)) > threshold)),
  abm_match(
    pair = "one_of", eligible = .group == "cops",
    among = .group == "people" & active,
    abm_tell(active ~ FALSE, jail ~ sample.int(max_jail, 1L), to = .partner,
             when = .group == "cops" & !is.na(.partner))
  ),
  abm_rules(jail ~ pmax(0L, jail - 1L))
)

source(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))), "..", "bench.R"))
run <- function(s, side, vision, ticks) {
  abm_run(rebellion_model(s, side, vision), go, ticks = ticks, seed = s, record = "final", progress = FALSE)
}
bench("Rebellion,small,tidyABM", function(s) run(s, 30, 4, 100))
bench("Rebellion,large,tidyABM", function(s) run(s, 50, 4, 150))
