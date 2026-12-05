library(tidyABM)

wolfsheep_model <- function(seed, n_sheep, n_wolves, dims, regrowth_time,
                            sheep_reproduce, wolf_reproduce,
                            delta_sheep = 5, delta_wolf = 13) {
  abm_setup(
    agents = list(
      patches = abm_agents(loc = ~seq_len(n), grown = ~sample(c(TRUE, FALSE), n, TRUE),
                           countdown = ~if_else(grown, regrowth_time,
                                                sample(0:(regrowth_time - 1), n, TRUE))),
      sheep = abm_agents(n = n_sheep, energy = ~sample(0:(2 * delta_sheep - 1), n, TRUE) + 0, loc = 0L),
      wolves = abm_agents(n = n_wolves, energy = ~sample(0:(2 * delta_wolf - 1), n, TRUE) + 0)),
    space = abm_space(type = "grid", dims = dims, on = "patches", torus = FALSE),
    globals = list(regrowth_time = regrowth_time, delta_sheep = delta_sheep,
                   delta_wolf = delta_wolf, sheep_reproduce = sheep_reproduce,
                   wolf_reproduce = wolf_reproduce),
    seed = seed)
}

go <- abm_go(
  # sheep: walk, lose energy, eat the grass (one sheep per grown patch), die or reproduce
  abm_move(to = "random_neighbour", who = "sheep"),
  abm_rules(energy ~ energy - 1, loc ~ .cell, when = .group == "sheep"),
  abm_match(pair = "opposite_group", sides = .group, .by = loc,
            eligible = .group == "sheep" | (.group == "patches" & grown),
            abm_rules(energy ~ energy + delta_sheep, when = .group == "sheep" & !is.na(.partner)),
            abm_rules(grown ~ FALSE, when = .group == "patches" & !is.na(.partner))),
  abm_death(when = .group == "sheep" & energy < 0),
  abm_birth(when = .group == "sheep" & runif(n()) <= sheep_reproduce,
            cost = energy ~ energy / 2),
  # wolves: the same, eating one sheep standing on their cell
  abm_move(to = "random_neighbour", who = "wolves"),
  abm_rules(energy ~ energy - 1, when = .group == "wolves"),
  abm_match(pair = "opposite_group", sides = .group, .by = .cell,
            eligible = .group %in% c("wolves", "sheep"),
            abm_rules(energy ~ energy + delta_wolf, when = .group == "wolves" & !is.na(.partner)),
            abm_death(when = .group == "sheep" & !is.na(.partner))),
  abm_death(when = .group == "wolves" & energy < 0),
  abm_birth(when = .group == "wolves" & runif(n()) <= wolf_reproduce,
            cost = energy ~ energy / 2),
  # grass
  abm_rules(grown ~ grown | countdown <= 0,
            countdown ~ case_when(grown ~ countdown, countdown <= 0 ~ regrowth_time,
                                  TRUE ~ countdown - 1L),
            when = .group == "patches"))

source(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))), "..", "bench.R"))
run <- function(s, ...) abm_run(wolfsheep_model(s, ...), go, ticks = 100, seed = s, record = "final", progress = FALSE)
bench("WolfSheep,small,tidyABM", function(s) run(s, 60, 40, c(25, 25), 20, 0.2, 0.1))
bench("WolfSheep,large,tidyABM", function(s) run(s, 1000, 500, c(100, 100), 10, 0.4, 0.2))
