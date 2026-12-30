# plot(<abm_result>): the model table over the ticks

test_that("plot() draws a panel per changing global and a line per run", {
  skip_if_not_installed("ggplot2")
  m <- abm_setup(agents = abm_agents(n = 5, x = 0),
                 globals = list(up = 0, fixed = 3, late = NA_real_, word = "a"))
  go <- abm_go(abm_rules(x ~ x + runif(n())), abm_global(up ~ up + 1, late ~ max(x)))
  one <- abm_run(m, go, ticks = 3, seed = 1, measures = list(top = ~max(x)))
  p <- plot(one)
  # what never changes and what is not a number are left out; `late` starts as NA
  expect_equal(levels(p$data$name), c("up", "late", "top"))
  expect_equal(p$data$value[p$data$name == "up"], one$model$up)
  expect_no_warning(ggplot2::ggplot_build(p))
  expect_equal(levels(plot(one, c("top", "fixed"))$data$name), c("top", "fixed"))

  # replicates of one setting share its colour, and a line is one run
  sweep <- abm_run(m, go, ticks = 3, seed = 1, reps = 2, params = list(fixed = c(1, 2)))
  d <- ggplot2::ggplot_build(plot(sweep, "up"))$data[[1]]
  expect_length(unique(d$group), 4L)
  expect_length(unique(d$colour), 2L)
  expect_equal(levels(plot(sweep)$data$setting), c("fixed = 1", "fixed = 2"))

  # scenarios keep the order they were given in
  scen <- abm_run(m, go, ticks = 3, seed = 1,
                  scenarios = list(none = NULL, jump = abm_shock(up ~ 50, start = 2)))
  expect_equal(levels(plot(scen)$data$setting), c("none", "jump"))

  expect_error(plot(one, "nope"), class = "tidyABM_bad_arg")
  expect_error(plot(one, "word"), class = "tidyABM_bad_arg")
  still <- abm_run(m, abm_go(abm_rules(x ~ x + 1)), ticks = 2, seed = 1)
  expect_error(plot(still), class = "tidyABM_nothing_to_plot")
})
