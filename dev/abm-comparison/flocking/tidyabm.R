library(tidyABM)

flocking_model <- function(seed, extent, n_birds, visual_distance, speed = 1.0,
                           cohere_factor = 0.03, separation = 1.0,
                           separate_factor = 0.015, match_factor = 0.05) {
  abm_setup(
    agents = abm_agents(n = n_birds, vx = ~runif(n) * 2 - 1, vy = ~runif(n) * 2 - 1,
                        nb = 0L, cx = 0, cy = 0, sx = 0, sy = 0, mx = 0, my = 0,
                        at = list(x = ~runif(n, 0, extent[1]), y = ~runif(n, 0, extent[2]))),
    space = abm_space(type = "continuous", dims = extent, torus = TRUE),
    globals = list(w = extent[1], h = extent[2], speed = speed, visual = visual_distance,
                   separation = separation, cohere_factor = cohere_factor,
                   separate_factor = separate_factor, match_factor = match_factor),
    seed = seed)
}

go <- abm_go(
  # headings to the neighbours, the shortest way round the torus
  abm_neighbours(
    nb ~ n(),
    cx ~ sum(.x - own_.x - w * round((.x - own_.x) / w)),
    cy ~ sum(.y - own_.y - h * round((.y - own_.y) / h)),
    sx ~ sum((.dist < separation) * -(.x - own_.x - w * round((.x - own_.x) / w))),
    sy ~ sum((.dist < separation) * -(.y - own_.y - h * round((.y - own_.y) / h))),
    mx ~ sum(vx), my ~ sum(vy),
    within = .dist <= visual & .id != own_.id, .default = 0),
  abm_rules(vx ~ vx + (cohere_factor * cx + separate_factor * sx + match_factor * mx) / pmax(nb, 1L),
            vy ~ vy + (cohere_factor * cy + separate_factor * sy + match_factor * my) / pmax(nb, 1L)),
  abm_rules(vx ~ vx / sqrt(vx^2 + vy^2), vy ~ vy / sqrt(vx^2 + vy^2)),
  abm_move(to = offset(vx * speed, vy * speed)))

source(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))), "..", "bench.R"))
run <- function(s, ...) abm_run(flocking_model(s, ...), go, ticks = 100, seed = s, record = "final", progress = FALSE)
bench("Flocking,small,tidyABM", function(s) run(s, c(100, 100), 200, 5.0))
bench("Flocking,large,tidyABM", function(s) run(s, c(150, 150), 400, 15.0))
