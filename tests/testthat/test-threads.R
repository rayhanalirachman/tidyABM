# The neighbour scans split their focal agents over worker threads: the result must
# not depend on the thread count. TIDYABM_THREAD_MIN_PAIRS = 0 forces threads on
# for these small steps.

run_threads <- function(model, go, threads, ticks = 6, seed = 3) {
  if (threads > 2) skip_on_cran() # (two cores at most there)
  withr::local_options(tidyABM.threads = threads)
  withr::local_envvar(TIDYABM_THREAD_MIN_PAIRS = "0")
  abm_run(model, go, ticks = ticks, seed = seed, record = "final", progress = FALSE)
}

test_that("a Schelling-like model is identical for 1 and 4 threads", {
  model <- function() {
    abm_setup(
      agents = abm_agents(n = 700, group = ~rep(1:2, length.out = n), same = 0L,
                          happy = FALSE, at = "unique"),
      space = abm_space(type = "grid", dims = c(30, 30), torus = FALSE),
      globals = list(min_to_be_happy = 3, radius = 1), seed = 5)
  }
  go <- abm_go(
    abm_neighbours(same ~ sum(group == own_group),
                   within = .dist <= radius * sqrt(2) + 1e-9 & .id != own_.id, .default = 0L),
    abm_rules(happy ~ same >= min_to_be_happy),
    abm_move(to = "random_empty", when = !happy))
  one <- run_threads(model(), go, 1)
  expect_identical(run_threads(model(), go, 4), one)
  expect_identical(run_threads(model(), go, 3, seed = 3), one)
})

test_that("a flocking-like model is identical for 1, 3 and 4 threads, bit for bit", {
  model <- function() {
    abm_setup(
      agents = abm_agents(n = 300, vx = ~runif(n) * 2 - 1, vy = ~runif(n) * 2 - 1,
                          nb = 0L, cx = 0, cy = 0, sx = 0, sy = 0, mx = 0, my = 0,
                          at = list(x = ~runif(n, 0, 60), y = ~runif(n, 0, 60))),
      space = abm_space(type = "continuous", dims = c(60, 60), torus = TRUE),
      globals = list(w = 60, h = 60, speed = 1, visual = 8, separation = 1,
                     cohere_factor = 0.03, separate_factor = 0.015, match_factor = 0.05),
      seed = 5)
  }
  go <- abm_go(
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
  one <- run_threads(model(), go, 1)
  four <- run_threads(model(), go, 4)
  expect_identical(run_threads(model(), go, 3), one)
  expect_true(same_bits(four$agents$vx, one$agents$vx))
  expect_true(same_bits(four$agents$cx, one$agents$cx))
  expect_identical(four, one)
})

test_that("tidyABM.threads accepts 1, a double, and NULL", {
  go <- abm_go(abm_neighbours(k ~ sum(group == own_group),
                              within = .dist <= 1.5 & .id != own_.id, .default = 0L))
  m <- function() abm_setup(
    agents = abm_agents(n = 50, group = ~rep(1:2, length.out = n), k = 0L, at = "unique"),
    space = abm_space(type = "grid", dims = c(10, 10), torus = FALSE), seed = 1)
  ref <- run_threads(m(), go, 1, ticks = 2)
  expect_identical(run_threads(m(), go, 2, ticks = 2), ref)
  withr::local_options(tidyABM.threads = NULL)
  withr::local_envvar(TIDYABM_THREAD_MIN_PAIRS = "0")
  expect_identical(abm_run(m(), go, ticks = 2, seed = 3, record = "final", progress = FALSE), ref)
})
