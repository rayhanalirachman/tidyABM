# params, reps and measures ------------------------------------------------

econ <- function(n = 30) {
  abm_setup(agents = abm_agents(n = n, m = 100), globals = list(step = 1, tax = 0))
}
give <- abm_go(
  abm_match(pair = "random", role = list(g = m > 0, r = TRUE)),
  abm_rules(m ~ if_else(.role == "g", m - step, m + step))
)

test_that("a single run keeps the columns it always had", {
  withr::local_seed(2001)
  r <- abm_run(econ(), give, ticks = 5, seed = 1)
  expect_named(r, c("agents", "model"))
  expect_named(r$agents, c("tick", ".id", ".group", "m"))
  expect_named(r$model, c("tick", "step", "tax"))
  expect_equal(attr(r, "runs"), 1L)
})

test_that("one run seed reproduces a world setup drew at random", {
  soup <- function(...) abm_setup(agents = abm_agents(n = 40, x = ~runif(n)), ...)
  noop <- abm_go(abm_rules(x ~ x))
  start <- function(r) r$agents$x[r$agents$tick == 0]
  # whatever the random state when the world was built
  one <- withr::with_seed(1, abm_run(soup(), noop, ticks = 1, seed = 5))
  two <- withr::with_seed(2, abm_run(soup(), noop, ticks = 1, seed = 5))
  expect_identical(start(one), start(two))
  other <- withr::with_seed(1, abm_run(soup(), noop, ticks = 1, seed = 6))
  expect_false(identical(start(one), start(other)))
  # a setup seed pins the world whatever the run's seed
  pinned <- soup(seed = 3)
  expect_identical(start(abm_run(pinned, noop, ticks = 1, seed = 5)), pinned$groups$agents$x)
  expect_identical(start(abm_run(pinned, noop, ticks = 1, seed = 6)), pinned$groups$agents$x)
  # no run seed: the world as built; a world edited by hand: run as it stands
  free <- soup()
  expect_identical(start(abm_run(free, noop, ticks = 1)), free$groups$agents$x)
  free$groups$agents$x[1] <- 99
  expect_identical(start(abm_run(free, noop, ticks = 1, seed = 5))[1], 99)
})

test_that("a single run is unaffected by the arguments it does not use", {
  withr::local_seed(2002)
  plain <- abm_run(econ(), give, ticks = 8, seed = 42)
  # reps = 1 and a one-value sweep are both one run, and one run uses `seed` as
  # given -- so every number pinned before these arguments existed still holds
  same <- abm_run(econ(), give, ticks = 8, seed = 42, reps = 1)
  expect_equal(as.data.frame(plain$agents), as.data.frame(same$agents))
  # a one-value sweep rebuilds the world; with a setup seed that is the world a
  # single run starts from, and the run keeps `seed` as given
  seeded <- abm_setup(agents = abm_agents(n = 30, m = 100),
                      globals = list(step = 1, tax = 0), seed = 3)
  swept <- abm_run(seeded, give, ticks = 8, seed = 42, params = list(step = 1))
  expect_equal(plain$agents$m, swept$agents$m)
})

test_that("reps runs the model that many times, tagged .run and .rep", {
  withr::local_seed(2003)
  r <- abm_run(econ(), give, ticks = 4, reps = 3, seed = 1)
  expect_equal(attr(r, "runs"), 3L)
  expect_equal(sort(unique(r$agents$.run)), 1:3)
  expect_equal(sort(unique(r$agents$.rep)), 1:3)
  expect_equal(nrow(r$agents), 3 * 5 * 30)
  expect_true(all(c(".run", ".rep") %in% names(r$model)))
})

test_that("replicates differ from each other but the experiment reproduces", {
  withr::local_seed(2004)
  once <- function() {
    m <- 
      abm_run(econ(), give, ticks = 30, reps = 4, seed = 7, record = "globals",
              measures = list(spread = ~stats::sd(m)))$model
    
    m$spread[m$tick == 30]
  }
  a <- once()
  expect_equal(length(a), 4L)
  expect_gt(length(unique(a)), 1L)   # the runs are not copies of one another
  expect_equal(a, once())            # but the experiment as a whole repeats
})

test_that("params overrides globals, one run per value", {
  withr::local_seed(2005)
  r <- abm_run(econ(), give, ticks = 6, seed = 1, record = "final",
               params = list(step = c(1, 5)))
  expect_equal(sort(unique(r$agents$step)), c(1, 5))
  expect_equal(attr(r, "runs"), 2L)
  # a bigger transfer spreads the money further in the same number of ticks
  spread <- vapply(split(r$agents$m, r$agents$.run), stats::sd, numeric(1))
  expect_gt(spread[[2]], spread[[1]])
})

test_that("several params give every combination, times reps", {
  withr::local_seed(2006)
  r <- abm_run(econ(), give, ticks = 2, seed = 1, record = "final",
               params = list(step = c(1, 2), tax = c(0, 1)), reps = 2)
  expect_equal(attr(r, "runs"), 8L)
  combos <- unique(r$agents[, c("step", "tax")])
  expect_equal(nrow(combos), 4L)
})

test_that("a params entry wrapped in list() is one run, not several", {
  withr::local_seed(2007)
  m <- abm_setup(agents = abm_agents(n = 10, x = 1),
                 globals = list(payoff = c(3, 0, 5, 1)))
  r <- abm_run(m, abm_go(abm_rules(x ~ x * payoff[1])), ticks = 2, seed = 1,
               params = list(payoff = list(c(2, 0, 4, 1))))
  expect_equal(attr(r, "runs"), 1L)
  expect_equal(r$agents$x[r$agents$tick == 2], rep(4, 10))
})

test_that("params only reaches globals", {
  withr::local_seed(2008)
  expect_error(abm_run(econ(), give, ticks = 2, params = list(degree = c(2, 4))),
               class = "tidyABM_bad_params")
  expect_error(abm_run(econ(), give, ticks = 2, params = list(c(1, 2))),
               class = "tidyABM_bad_params")
})

test_that("measures record one value per tick without keeping the population", {
  withr::local_seed(2009)
  r <- abm_run(econ(), give, ticks = 5, seed = 1, record = "globals",
               measures = list(total = ~sum(m), top = ~max(m)))
  expect_equal(nrow(r$agents), 0L)
  meas <- r$model
  expect_named(meas, c("tick", "step", "tax", "total", "top"))
  expect_equal(meas$tick, 0:5)
  expect_equal(meas$total, rep(3000, 6))   # a pure transfer conserves the money
  expect_gte(meas$top[[6]], meas$top[[1]])
})

test_that("a measure is invisible to the model that produced it", {
  withr::local_seed(2010)
  r <- abm_run(econ(), give, ticks = 3, seed = 1,
               measures = list(total = ~sum(m)))
  expect_false("total" %in% names(r$agents))
  # a rule reaching for it does not find it, the way it would find a global
  expect_error(
    abm_run(econ(), abm_go(abm_rules(m ~ total)), ticks = 1, seed = 1,
            measures = list(total = ~sum(m))),
    "total"
  )
})

test_that("a measure must collapse to one value and cannot take a reserved name", {
  withr::local_seed(2011)
  expect_error(abm_run(econ(), give, ticks = 2, measures = list(x = ~m)),
               class = "tidyABM_bad_measures")
  expect_error(abm_run(econ(), give, ticks = 2, measures = list(tick = ~sum(m))),
               class = "tidyABM_bad_measures")
  expect_error(abm_run(econ(), give, ticks = 2, measures = list(x = m ~ sum(m))),
               class = "tidyABM_bad_measures")
  expect_error(abm_run(econ(), give, ticks = 2, measures = list(~sum(m))),
               class = "tidyABM_bad_measures")
})

test_that("measures carry the run columns when there is more than one run", {
  withr::local_seed(2012)
  r <- abm_run(econ(), give, ticks = 3, seed = 1, record = "globals", reps = 2,
               params = list(step = c(1, 2)),
               measures = list(total = ~sum(m)))
  meas <- r$model
  expect_named(meas, c(".run", ".rep", "step", "tick", "tax", "total"))
  expect_equal(nrow(meas), 4 * 4)
})

test_that("a check that holds lets the run finish and changes nothing", {
  withr::local_seed(2017)
  plain <- abm_run(econ(), give, ticks = 6, seed = 3)
  checked <- abm_run(econ(), give, ticks = 6, seed = 3,
                     checks = list(money = ~sum(m) == 3000))
  expect_equal(checked$agents, plain$agents)
  expect_equal(checked$model, plain$model)
})

test_that("a check that fails stops the run at the tick it fails", {
  withr::local_seed(2018)
  leak <- abm_go(abm_global(t ~ t + 1), abm_rules(m ~ m - (t == 3)))
  m <- abm_setup(agents = abm_agents(n = 5, m = 10), globals = list(t = 0))
  err <- expect_error(abm_run(m, leak, ticks = 6, checks = list(money = ~sum(m) == 50)),
                      class = "tidyABM_check_failed")
  expect_equal(err$tick, 3L)
  expect_equal(err$check, "money")
  expect_match(conditionMessage(err), "ticks = 3")
  # inconsistent starting stocks fail before any step has run
  err0 <- expect_error(abm_run(m, leak, ticks = 6, checks = list(money = ~sum(m) == 49)),
                       class = "tidyABM_check_failed")
  expect_equal(err0$tick, 0L)
})

test_that("NA fails a check", {
  m <- abm_setup(agents = abm_agents(n = 3, m = NA_real_))
  err <- expect_error(abm_run(m, give, ticks = 1, checks = list(ok = ~sum(m) > 0)),
                      class = "tidyABM_check_failed")
  expect_equal(err$tick, 0L)
})

test_that("a check must be a named one-sided formula returning one logical", {
  withr::local_seed(2019)
  expect_error(abm_run(econ(), give, ticks = 1, checks = list(total = ~sum(m))),
               class = "tidyABM_bad_checks")
  expect_error(abm_run(econ(), give, ticks = 1, checks = list(two = ~c(TRUE, TRUE))),
               class = "tidyABM_bad_checks")
  expect_error(abm_run(econ(), give, ticks = 1, checks = list(~sum(m) == 3000)),
               class = "tidyABM_bad_checks")
  expect_error(abm_run(econ(), give, ticks = 1, checks = list(a = m ~ TRUE)),
               class = "tidyABM_bad_checks")
})

test_that("in a sweep the failed check names the run", {
  withr::local_seed(2020)
  m <- abm_setup(agents = abm_agents(n = 4, m = 10), globals = list(leak = 0))
  go <- abm_go(abm_rules(m ~ m - leak / n()))
  err <- expect_error(abm_run(m, go, ticks = 2, seed = 1, params = list(leak = c(0, 2)),
                              checks = list(money = ~abs(sum(m) - 40) < 1e-9)),
                      class = "tidyABM_check_failed")
  expect_equal(err$run, 2L)
  expect_equal(err$tick, 1L)
  expect_match(conditionMessage(err), "leak = 2")
})

test_that("a parameter is not repeated in the globals it came from", {
  withr::local_seed(2013)
  g <- abm_run(econ(), give, ticks = 2, seed = 1,
                           params = list(step = c(1, 2)))$model
  expect_equal(sum(names(g) == "step"), 1L)
  expect_equal(sort(unique(g$step)), c(1, 2))
})

test_that("edges from several runs are stacked and tagged", {
  withr::local_seed(2014)
  m <- abm_setup(agents = abm_agents(n = 12, x = 1),
                 network = abm_network(type = "random", degree = 2),
                 globals = list(k = 1))
  r <- abm_run(m, abm_go(abm_match(pair = "network"), abm_rules(x ~ x + k)),
               ticks = 2, seed = 1, reps = 3)
  e <- abm_edges(r)
  expect_true(".run" %in% names(e))
  expect_equal(sort(unique(e$.run)), 1:3)
})

test_that("seed and reps are checked rather than silently misread", {
  withr::local_seed(2015)
  # `seed = 1:20` used to run once, on seed 1
  expect_error(abm_run(econ(), give, ticks = 2, seed = c(1, 2, 3)),
               class = "tidyABM_bad_seed")
  expect_error(abm_run(econ(), give, ticks = 2, reps = 0),
               class = "tidyABM_bad_reps")
  expect_error(abm_run(econ(), give, ticks = 2, reps = c(2, 3)),
               class = "tidyABM_bad_reps")
})

test_that("an experiment leaves the caller's random state alone", {
  withr::local_seed(2016)
  set.seed(7); before <- runif(3)
  invisible(abm_run(econ(), give, ticks = 3, reps = 4, seed = 123,
                    record = "globals"))
  set.seed(7); after <- runif(3)
  expect_equal(before, after)
})

test_that("a measure sits beside the globals in `$model`, keys first", {
  r <- abm_run(econ(), give, ticks = 2, reps = 2, seed = 1,
               params = list(step = c(1, 2)), measures = list(total = ~sum(m)))
  expect_named(r$model, c(".run", ".rep", "step", "tick", "tax", "total"))
  expect_equal(r$model$step, rep(c(1, 2), each = 6))
  expect_named(r$agents, c(".run", ".rep", "step", "tick", ".id", ".group", "m"))
})

test_that("a measure cannot share a name with a global or a parameter", {
  expect_error(abm_run(econ(), give, ticks = 2, measures = list(step = ~sum(m))),
               class = "tidyABM_bad_measures")
  world <- function(k) econ()
  expect_error(abm_run(world, give, ticks = 2, params = list(k = 1),
                       measures = list(k = ~sum(m))),
               class = "tidyABM_bad_measures")
  # a global that only appears during the run is caught when the table is built
  late <- abm_go(abm_global(total ~ sum(m)))
  expect_error(abm_run(econ(), late, ticks = 2, measures = list(total = ~sum(m))),
               class = "tidyABM_bad_measures")
})

# a world per run -------------------------------------------------------------

world <- function(net, n = 20) {
  abm_setup(agents = abm_agents(n = n, w = ~runif(n)),
            network = abm_network(net, degree = 2))
}
count <- abm_go(abm_neighbours(deg ~ n()),
                abm_global(edges ~ sum(deg) / 2, w1 ~ w[1]))

test_that("a function model builds a fresh world for every run", {
  r <- abm_run(world, count, ticks = 1, reps = 4, seed = 1, record = "globals",
               params = list(net = "poisson"))
  g <- as.data.frame(r$model)
  g <- g[g$tick == 1, ]
  expect_equal(nrow(g), 4)
  # a built world would repeat the starting population and the graph
  expect_gt(length(unique(g$w1)), 1)
  expect_gt(length(unique(g$edges)), 1)
})

test_that("a function model can sweep what a built world cannot", {
  r <- abm_run(world, count, ticks = 1, seed = 1, record = "globals",
               params = list(net = c("ring", "poisson"), n = c(10, 30)))
  g <- as.data.frame(r$model)
  g <- g[g$tick == 1 & g$net == "ring", ]
  expect_equal(g$edges[order(g$n)], c(10, 30))   # a degree-2 ring has n edges
})

test_that("worlds and runs reproduce from the experiment seed", {
  go <- function() abm_run(world, count, ticks = 2, reps = 3, seed = 7,
                           record = "globals", params = list(net = "poisson"))
  expect_equal(as.data.frame(go()$model), as.data.frame(go()$model))
})

test_that("the run's draws are not the setup's replayed", {
  # setup draws w = runif(n) from the run's seed; if the run restarted that
  # stream, its first runif(n()) would equal w
  m <- function() abm_setup(agents = abm_agents(n = 50, w = ~runif(n), u = 0))
  go <- abm_go(abm_rules(u ~ runif(n()), .scope = "population"))
  r <- abm_run(m, go, ticks = 1, seed = 3, record = "all")
  last <- r$agents[r$agents$tick == 1, ]
  expect_false(isTRUE(all.equal(last$u, last$w)))
})

test_that("params must be arguments of the function, and it must return a model", {
  expect_error(abm_run(world, count, ticks = 1, params = list(qo = 1)),
               class = "tidyABM_bad_params")
  expect_error(abm_run(function() 1, count, ticks = 1), class = "tidyABM_bad_model")
  expect_error(abm_run(1, count, ticks = 1), class = "tidyABM_bad_model")
})

# a built world rebuilt per run ------------------------------------------------

noop <- abm_go(abm_global(t0 ~ 0))

test_that("a sweep rebuilds the world with the run's parameters in its globals", {
  m <- abm_setup(agents = abm_agents(n = 10, sick = ~seq_len(n) <= p0 * n),
                 globals = list(p0 = 0, a = 1, b = ~a * 3))
  r <- abm_run(m, noop, ticks = 0, seed = 1, params = list(p0 = c(0, 0.5)))
  expect_equal(as.vector(tapply(r$agents$sick, r$agents$.run, sum)), c(0, 5))
  g <- abm_run(m, noop, ticks = 0, seed = 1, params = list(a = c(1, 10)))$model
  expect_equal(g$b, c(3, 30))
})

test_that("n, degree and dims read globals, and so can be swept", {
  m <- abm_setup(agents = abm_agents(n = N, x = 1),
                 network = abm_network("ring", degree = k),
                 globals = list(N = 10, k = 2))
  expect_equal(n_agents(m), 10)
  r <- abm_run(m, noop, ticks = 0, seed = 1, params = list(N = c(10, 20), k = c(2, 4)))
  sizes <- as.data.frame(dplyr::count(r$agents, N, k))
  expect_equal(sizes$n, sizes$N)
  e <- as.data.frame(dplyr::count(abm_edges(r), N, k))
  expect_equal(e$n, e$N * e$k / 2)
  g <- abm_setup(agents = abm_grid(dims = c(w, w)), globals = list(w = 3))
  expect_equal(n_agents(g), 9)
  rg <- abm_run(g, noop, ticks = 0, seed = 1, params = list(w = c(3, 4)))
  expect_equal(as.vector(table(rg$agents$w)), c(9, 16))
})

test_that("an R variable keeps winning over a global in setup's arguments", {
  N <- 5
  m <- abm_setup(agents = abm_agents(n = N, x = 1), globals = list(N = 100))
  expect_equal(n_agents(m), 5)
  k <- 1
  m2 <- abm_setup(agents = abm_agents(n = 2, x = k), globals = list(k = 50))
  expect_equal(m2$groups$agents$x, c(1, 1))
  f <- function(k) abm_setup(agents = abm_agents(n = 2, x = k), globals = list(k = 1))
  expect_equal(f(7)$groups$agents$x, c(7, 7))
  # sweeping it would change nothing in setup, so it is refused
  expect_error(abm_run(m, noop, ticks = 0, params = list(N = c(5, 10))),
               class = "tidyABM_shadowed_param")
  expect_error(abm_run(f(7), noop, ticks = 0, params = list(k = 1:2)),
               class = "tidyABM_shadowed_param")
})

test_that("a rebuild sees the values setup saw, not later ones", {
  size <- 3
  w <- abm_setup(agents = abm_agents(n = size, x = 1))
  size <- 8
  expect_equal(nrow(abm_run(w, noop, ticks = 0, reps = 2, seed = 1)$agents), 6)
  l <- list()
  for (k in 1:3) l[[k]] <- abm_setup(agents = abm_agents(n = 2, x = k))
  expect_equal(abm_run(l[[1]], noop, ticks = 0, reps = 2, seed = 1)$agents$x, rep(1, 4))
  v0 <- 1
  helper <- function(n) rep(v0 * mult, n)
  mult <- 2
  pre <- abm_agents(n = 2, y = ~helper(n))
  w2 <- abm_setup(agents = list(a = abm_agents(n = 2, x = ~rep(v0, n)), b = pre),
                  globals = list(p = 1, tot = ~sum(x, na.rm = TRUE) * v0))
  v0 <- 99
  mult <- 50
  r <- abm_run(w2, noop, ticks = 0, reps = 2, seed = 1)
  expect_equal(r$agents$x[r$agents$.group == "a"], rep(1, 4))
  expect_equal(r$agents$y[r$agents$.group == "b"], rep(2, 4))
  expect_equal(r$model$tot, c(2, 2))
  tmp <- 2
  w3 <- abm_setup(agents = abm_agents(n = tmp, x = 1))
  rm(tmp)
  expect_equal(nrow(abm_run(w3, noop, ticks = 0, reps = 2, seed = 1)$agents), 4)
  # a swept global still reaches the rebuild
  q <- 1
  w4 <- abm_setup(agents = abm_agents(n = 2, x = ~rep(q * p, n)), globals = list(p = 1))
  q <- 10
  expect_equal(abm_run(w4, noop, ticks = 0, params = list(p = c(1, 3)))$agents$x, c(1, 1, 3, 3))
})

test_that("with a setup seed, every rebuild starts from the same population", {
  m <- abm_setup(agents = abm_agents(n = 20, w = ~runif(n), sick = ~w < p0),
                 globals = list(p0 = 0.5, step = 1), seed = 4)
  r <- abm_run(m, noop, ticks = 0, seed = 1, params = list(p0 = c(0.2, 0.8)))
  expect_identical(r$agents$w[r$agents$.run == 1], r$agents$w[r$agents$.run == 2])
  expect_identical(r$agents$sick[r$agents$.run == 2], r$agents$w[r$agents$.run == 2] < 0.8)
  # a sweep on what setup never reads, and replicates, are the runs they were
  go <- abm_go(abm_rules(w ~ w + runif(n()) * step))
  r <- abm_run(m, go, ticks = 3, seed = 9, reps = 2, params = list(step = 1:2))
  s <- tidyABM:::run_seeds(9, 4)
  for (i in 1:4) {
    one <- m
    one$globals$step <- c(1, 1, 2, 2)[[i]]
    expect_identical(r$agents$w[r$agents$.run == i], abm_run(one, go, ticks = 3, seed = s[[i]])$agents$w)
  }
})

test_that("without a setup seed, each run draws its world as a function model would", {
  m <- abm_setup(agents = abm_agents(n = 5, w = ~runif(n)), network = abm_network("poisson", degree = 2))
  f <- function() abm_setup(agents = abm_agents(n = 5, w = ~runif(n)),
                            network = abm_network("poisson", degree = 2))
  go <- abm_go(abm_rules(w ~ w + runif(n())))
  r <- abm_run(m, go, ticks = 2, seed = 1, reps = 3)
  expect_identical(r, abm_run(f, go, ticks = 2, seed = 1, reps = 3))
  expect_identical(abm_edges(r), abm_edges(abm_run(f, go, ticks = 2, seed = 1, reps = 3)))
  expect_equal(length(unique(r$agents$w[r$agents$tick == 0])), 15)
  expect_identical(abm_run(m, go, ticks = 2, seed = 1, reps = 3, cores = 2), r)
})

test_that("a world changed by hand is not silently rebuilt", {
  m <- abm_setup(agents = abm_agents(n = 5, x = 1), globals = list(s = 1))
  m$groups$agents$x[1] <- 2
  expect_no_error(abm_run(m, noop, ticks = 1, seed = 1))
  expect_error(abm_run(m, noop, ticks = 1, seed = 1, reps = 2), class = "tidyABM_edited_model")
  m2 <- abm_setup(agents = abm_agents(n = 5, x = 1), globals = list(s = 1))
  m2$globals$s <- 3
  expect_error(abm_run(m2, noop, ticks = 1, params = list(s = 1:2)), class = "tidyABM_edited_model")
  # with a setup seed and nothing setup reads swept, the world is not rebuilt
  # and keeps the change
  m3 <- abm_setup(agents = abm_agents(n = 5, x = ~s), globals = list(s = 1, t = 0), seed = 1)
  m3$groups$agents$x[1] <- 2
  r <- abm_run(m3, noop, ticks = 0, seed = 1, reps = 2, params = list(t = 1:2))
  expect_equal(r$agents$x[r$agents$.id == 1], rep(2, 4))
  expect_error(abm_run(m3, noop, ticks = 0, params = list(s = 1:2)), class = "tidyABM_edited_model")
})

test_that("the reps hint says the setup seed fixes the population", {
  rm(list = ls(tidyABM:::.setup_hint), envir = tidyABM:::.setup_hint)
  m <- abm_setup(agents = abm_agents(n = 5, x = ~runif(n)))
  expect_no_message(abm_run(m, noop, ticks = 1, reps = 2, seed = 1, progress = FALSE))
  m <- abm_setup(agents = abm_agents(n = 5, x = ~runif(n)), seed = 1)
  expect_message(abm_run(m, noop, ticks = 1, reps = 2, seed = 1, progress = FALSE),
                 "same population", class = "tidyABM_stochastic_setup_hint")
})

# cores ----------------------------------------------------------------------

test_that("a parallel sweep returns exactly the serial result", {
  go <- function(..., seed = 1) abm_run(econ(), give, ticks = 3, reps = 3,
                                        seed = seed, params = list(step = 1:2), ...)
  expect_identical(go(cores = 2), go(cores = 1))
  # no seed: each run's seed comes from the caller's stream, so cores still
  # cannot change the result
  expect_identical(withr::with_seed(5, go(cores = 2, seed = NULL)$agents),
                   withr::with_seed(5, go(cores = 1, seed = NULL)$agents))
})

test_that("a function model runs in parallel, and a failed check surfaces", {
  r <- function(...) abm_run(world, count, ticks = 1, reps = 2, seed = 7,
                             record = "globals", params = list(net = "poisson"), ...)
  expect_identical(r(cores = 2), r(cores = 1))
  m <- abm_setup(agents = abm_agents(n = 5, m = 10))
  expect_error(abm_run(m, give, ticks = 1, reps = 2, cores = 2,
                       checks = list(no = ~FALSE)), class = "tidyABM_check_failed")
})

test_that("a parallel sweep raises the runs' warnings, messages and first error", {
  loud <- abm_go(abm_rules(m ~ {
    message("m is ", m[[1]])
    warning("w is ", m[[1]])
    if (m[[1]] > 1) stop("too big at ", m[[1]])
    m
  }))
  heard <- function(cores, k) {
    said <- character()
    err <- tryCatch(withCallingHandlers({
      abm_run(function(k) abm_setup(agents = abm_agents(n = 2, m = k)), loud, ticks = 1,
              params = list(k = k), seed = 1, cores = cores)
      NULL
    }, warning = function(w) {
      said <<- c(said, conditionMessage(w))
      invokeRestart("muffleWarning")
    }, message = function(m) {
      said <<- c(said, conditionMessage(m))
      invokeRestart("muffleMessage")
    }), error = conditionMessage)
    list(said, err)
  }
  expect_identical(heard(2, c(0, 1, 1, 0)), heard(1, c(0, 1, 1, 0)))
  # runs 2 and 3 both fail: the earlier one is reported, whichever worker had it
  expect_identical(heard(2, c(0, 2, 3, 0)), heard(1, c(0, 2, 3, 0)))
  # run 1 itself fails (runs in caller on Unix): still reports warnings, messages and error
  expect_identical(heard(2, c(2, 0, 1)), heard(1, c(2, 0, 1)))
})

test_that("parallel sweep agrees across 1/2/4 cores, packs strings, and preserves .Random.seed", {
  skip_on_cran()
  withr::local_envvar(`_R_CHECK_LIMIT_CORES_` = NA) # (4 workers under `R CMD check --as-cran`)
  big <- abm_setup(agents = abm_agents(n = 300, m = 10, tag = rep(c("a", "b", "c"), 100)),
                   globals = list(step = 1))
  go <- function(cores) abm_run(big, give, ticks = 4, reps = 4, seed = 11, cores = cores)
  set.seed(42)
  before <- .Random.seed
  r1 <- go(1)
  r2 <- go(2)
  r4 <- go(4)
  expect_identical(.Random.seed, before)
  expect_identical(r2, r1)
  expect_identical(r4, r1)
  # exercise pack_strings / unpack_strings directly on >1000-row population
  p <- pack_strings(r1$agents)
  expect_identical(unpack_strings(p), r1$agents)
})

test_that("a parallel sweep moves the progress bar, and changes nothing else", {
  steps <- integer()
  testthat::local_mocked_bindings(
    cli_progress_update = function(inc = NULL, ..., id = NULL) {
      steps <<- c(steps, as.integer(inc %||% 1L))
      invisible(id)
    }, .package = "cli")
  sweep <- function(cores, progress = TRUE) {
    abm_run(econ(), give, ticks = 2, reps = 7, seed = 3, cores = cores, progress = progress)
  }
  quiet <- sweep(1, FALSE)
  expect_identical(steps, integer())
  expect_identical(sweep(1), quiet)
  expect_identical(steps, rep(1L, 7))
  steps <- integer()
  expect_identical(sweep(2), quiet)
  expect_identical(sum(steps), 7L)
  expect_gt(length(steps), 1L) # it moves before the sweep is over
  # no bar, no batches: the runs are shared out once
  steps <- integer()
  expect_identical(sweep(2, FALSE), quiet)
  expect_identical(steps, integer())
})

test_that("cores defaults to two, and to one where forking is no default", {
  withr::local_options(tidyABM.cores = NULL, mc.cores = NULL)
  forks <- .Platform$OS.type == "unix" && .Platform$GUI == "X11"
  two <- if (forks) 2L else 1L
  expect_identical(default_cores(), two)
  withr::with_options(list(mc.cores = 3L), expect_identical(default_cores(), 3L))
  withr::with_options(list(mc.cores = 3L, tidyABM.cores = 1),
                      expect_identical(default_cores(), 1))
  withr::with_options(list(tidyABM.cores = 0),
                      expect_error(abm_run(econ(), give, ticks = 1),
                                   class = "tidyABM_bad_cores"))
})

test_that("a worker of a sweep uses one thread unless the user chose a number", {
  threads <- function() packing_run(function(i) list(n = getOption("tidyABM.threads")))(1)$n
  withr::local_options(tidyABM.threads = NULL)
  expect_identical(threads(), 1L)
  expect_null(getOption("tidyABM.threads"))
  withr::with_options(list(tidyABM.threads = 3), expect_identical(threads(), 3))
})

test_that("cores must be a whole number or \"max\"", {
  for (bad in list(0, 1.5, "all", NA, c(1, 2))) {
    expect_error(abm_run(econ(), give, ticks = 1, cores = bad),
                 class = "tidyABM_bad_cores")
  }
})

test_that("text columns of recorded runs are ordinary character vectors", {
  withr::local_options(tidyABM.engine = "auto") # only the Rust engine makes this layout
  world <- abm_setup(list(
    a = abm_agents(n = 6, s = ~rep(c("x", NA, "y"), 2)),
    b = abm_agents(n = 4, u = ~letters[1:4])
  ), seed = 1)
  go <- abm_go(abm_rules(s ~ if_else(runif(n()) < 0.5, "new", s), when = .group == "a"))
  sweep <- function() abm_run(world, go, ticks = 3, reps = 3, seed = 1, cores = 1)$agents
  made <- sweep()
  expect_false(is.null(rs_chr_parts(made$s))) # the layout under test
  plain <- vapply(seq_along(made$s), function(i) made$s[[i]], "")
  expect_identical(made$.group, rep(rep(c("a", "b"), c(6, 4)), 12))
  expect_identical(which(is.na(made$s)), which(is.na(plain)))
  # a change to one copy stays in it
  kept <- made$s
  made$s[2] <- "changed"
  expect_identical(kept, plain)
  expect_identical(made$s, replace(plain, 2, "changed"))
  # saved as plain text; the laid-out vector is the same
  file <- withr::local_tempfile()
  saveRDS(sweep(), file)
  expect_identical(readRDS(file)$s, plain)
  expect_identical(toupper(sweep()$s), toupper(plain))
})
