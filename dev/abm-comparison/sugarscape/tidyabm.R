library(tidyABM)

# Sugarscape (Epstein & Axtell 1996, Growing Artificial Societies) -- Rule M + Rule G1
# Two sugar mountains on a torus; agents scan along the 4 axes up to `vision`,
# move to the richest unoccupied cell, harvest sugar, pay metabolism, die if wealth <= 0.
peak <- function(x, y, px, py, sig) 4 * exp(-((x - px)^2 + (y - py)^2) / (2 * sig^2))

sugarscape_model <- function(seed, side, n_people) {
  p1 <- round(side * 0.30); p2 <- round(side * 0.70); sig <- side * 0.18
  abm_setup(
    agents = list(
      patches = abm_agents(
        capacity = ~as.integer(round(pmax(peak(.x, .y, p1, p2, sig), peak(.x, .y, p2, p1, sig)))),
        sugar    = ~capacity
      ),
      people = abm_agents(
        n          = n_people,
        vision     = ~sample.int(6L, n, TRUE),
        metabolism = ~sample.int(4L, n, TRUE),
        wealth     = ~sample(5L:25L, n, TRUE),
        at         = "unique"
      )
    ),
    space = abm_space(type = "grid", dims = c(side, side), on = "patches",
                      diagonals = FALSE, torus = TRUE),
    seed  = seed
  )
}

go <- abm_go(
  abm_move(who = "people", to = uphill(sugar),
           range = vision, axes_only = TRUE, avoid_occupied = TRUE),
  abm_rules(wealth ~ wealth + cell_sugar - metabolism, when = .group == "people"),
  abm_tell(sugar ~ 0L, to = .cell, when = .group == "people"),
  abm_death(when = .group == "people" & wealth <= 0L),
  abm_rules(sugar ~ pmin(capacity, sugar + 1L))
)

source(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))), "..", "bench.R"))
run <- function(s, side, np, ticks) abm_run(sugarscape_model(s, side, np), go, ticks = ticks, seed = s, record = "final", progress = FALSE)
bench("Sugarscape,small,tidyABM", function(s) run(s, 30, 200, 100))
bench("Sugarscape,large,tidyABM", function(s) run(s, 50, 400, 200))
