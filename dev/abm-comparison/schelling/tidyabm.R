library(tidyABM)

schelling_model <- function(seed, numagents, griddims, min_to_be_happy, radius) {
  abm_setup(
    agents = abm_agents(n = numagents, group = ~rep(1:2, length.out = n),
                        same = 0L, happy = FALSE, at = "unique"),
    space = abm_space(type = "grid", dims = griddims, torus = FALSE),
    globals = list(min_to_be_happy = min_to_be_happy, radius = radius),
    seed = seed)
}

go <- abm_go(
  # neighbours within `radius` cells (Chebyshev): on whole-number cells that is a
  # Euclidean distance of at most radius * sqrt(2)
  abm_neighbours(same ~ sum(group == own_group),
                 within = .dist <= radius * sqrt(2) + 1e-9 & .id != own_.id, .default = 0L),
  abm_rules(happy ~ same >= min_to_be_happy),
  abm_move(to = "random_empty", when = !happy))

source(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))), "..", "bench.R"))
run <- function(s, ...) abm_run(schelling_model(s, ...), go, ticks = 20, seed = s, record = "final", progress = FALSE)
bench("Schelling,small,tidyABM", function(s) run(s, 1000, c(40, 40), 3, 1))
bench("Schelling,large,tidyABM", function(s) run(s, 8000, c(100, 100), 8, 2))
