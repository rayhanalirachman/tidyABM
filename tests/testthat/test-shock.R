# abm_shock() and abm_run(scenarios =) ------------------------------------

shock_world <- function() {
  abm_setup(agents = abm_agents(n = 20, x = 0), globals = list(G = 20, Y = 0))
}
shock_go <- abm_go(
  abm_rules(x ~ x + runif(n())),
  abm_global(Y ~ G + sum(x))
)

test_that("a shock sets a global inside its window and restores it after", {
  r <- abm_run(shock_world(), shock_go, ticks = 8, seed = 1, record = "globals",
               scenarios = list(base = NULL,
                                pulse = abm_shock(G ~ 25, start = 3, end = 5),
                                step = abm_shock(G ~ 25, start = 3)))
  m <- r$model
  expect_named(m, c(".scenario", "tick", "G", "Y"))   # no kept-value column
  G <- function(s) m$G[m$.scenario == s]
  expect_equal(G("base"), rep(20, 9))
  expect_equal(G("pulse"), c(20, 20, 20, 25, 25, 25, 20, 20, 20))
  expect_equal(G("step"), c(20, 20, 20, rep(25, 6)))
  # the same draws in every scenario: Y differs by exactly the shock
  Y <- function(s) m$Y[m$.scenario == s]
  expect_equal(Y("pulse") - Y("base"), G("pulse") - G("base"))
  expect_equal(Y("step") - Y("base"), G("step") - G("base"))
})

test_that("scenarios pair every run of a sweep", {
  r <- abm_run(shock_world(), shock_go, ticks = 4, reps = 3, seed = 7,
               params = list(G = c(10, 20)), record = "final",
               scenarios = list(base = NULL, up = abm_shock(G ~ G * 0 + 50, start = 2)))
  m <- r$model
  expect_identical(names(m)[1:4], c(".scenario", ".run", ".rep", "G"))
  expect_equal(attr(r, "runs"), 12L)
  b <- m[m$.scenario == "base" & m$tick == 1, ]
  u <- m[m$.scenario == "up" & m$tick == 1, ]
  expect_identical(b$Y, u$Y)              # identical before the shock, run by run
  expect_true(all(r$agents$.scenario %in% c("base", "up")))
})

test_that("several shocks make one scenario", {
  w <- abm_setup(agents = abm_agents(n = 2, x = 0), globals = list(a = 0, b = 0))
  r <- abm_run(w, abm_go(abm_rules(x ~ x)), ticks = 4, record = "globals",
               scenarios = list(both = list(abm_shock(a ~ 1, start = 2),
                                            abm_shock(b ~ .tick, start = 3, end = 3))))
  expect_equal(r$model$a, c(0, 0, 1, 1, 1))
  expect_equal(r$model$b, c(0, 0, 0, 3, 0))
})

test_that("bad shocks and scenarios are refused", {
  expect_error(abm_shock(G ~ 1), class = "tidyABM_bad_shock")
  expect_error(abm_shock(G ~ 1, start = 0), class = "tidyABM_bad_shock")
  expect_error(abm_shock(G ~ 1, start = 5, end = 4), class = "tidyABM_bad_shock")
  expect_error(abm_shock(G = 1, start = 2), class = "tidyABM_bad_arg")
  run <- function(sc) abm_run(shock_world(), shock_go, ticks = 2, scenarios = sc)
  expect_error(run(abm_shock(G ~ 1, start = 1)), class = "tidyABM_bad_scenarios")
  expect_error(run(list(NULL, a = NULL)), class = "tidyABM_bad_scenarios")
  expect_error(run(list(a = 1)), class = "tidyABM_bad_scenarios")
  expect_error(run(list(a = abm_shock(nope ~ 1, start = 1))), class = "tidyABM_bad_scenarios")
})

test_that("a shock that ends works with measures, whatever `end` is", {
  m <- abm_setup(agents = abm_agents(n = 3, x = 1), globals = list(G = 20))
  for (end in c(2, 3, 5, 6, 1e10)) {
    res <- abm_run(m, abm_go(abm_rules(x ~ x + G)), ticks = 5, seed = 1,
                   measures = list(g = ~G, mean_x = ~mean(x)),
                   scenarios = list(pulse = abm_shock(G ~ 25, start = 2, end = end)))
    g <- ifelse(0:5 >= 2 & 0:5 <= end, 25, 20)
    expect_equal(res$model$g, g)
    expect_equal(res$model$mean_x, 1 + cumsum(c(0, g[-1])))
  }
})
