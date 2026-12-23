# Neighbour joins and pairwise matches the loop indexes instead of comparing
# every pair: same result and same draws as the R engine, and run natively.

pair_model <- function(n = 40) {
  abm_setup(abm_agents(
    n = n, x = ~runif(n), k = ~sample(1:5, n, TRUE), l = ~runif(n) < 0.6,
    s = ~sample(c("a", "b", "c"), n, TRUE), g = ~sample(c(1:4, NA), n, TRUE),
    p = ~sample(n), na = ~ifelse(runif(n) < 0.3, NA, runif(n)), y = 0, z = 0L),
    globals = list(q = 0), network = abm_network("random", degree = 3), seed = 4)
}

expect_native_pairs <- function(m, go, what) {
  withr::local_options(tidyABM.rng = "r", tidyABM.engine = "both")
  expect_no_error(suppressWarnings(abm_run(m, go, ticks = 2, seed = 3)), message = what)
  withr::local_options(tidyABM.engine = "rust")
  .rl_last$stats <- NULL
  suppressWarnings(abm_run(m, go, ticks = 2, seed = 3))
  expect(!is.null(.rl_last$stats) && .rl_last$stats[[1]] > 0, paste(what, "did not run natively"))
}

test_that("neighbour formulas and joins are native and agree with R", {
  m <- pair_model()
  rules <- rlang::exprs(sum(x * own_x), sum(s == "a") / n(), x[sample(n(), 1)],
                        mean(x[x > own_x]), sum(runif(n()) < 0.5))
  withins <- rlang::exprs(NULL, g == own_g, g == own_g & .id != own_.id,
                          abs(x - own_x) <= 0.1, x > own_x)
  for (r in rules) for (w in withins) {
    f <- rlang::new_formula(quote(y), r)
    go <- abm_go(rlang::inject(abm_neighbours(!!f, within = !!w)))
    expect_native_pairs(m, go, paste(deparse1(r), "within", deparse1(w)))
  }
})

test_that("pairwise `among` and `weight` are native and agree with R", {
  m <- pair_model()
  amongs <- rlang::exprs(NULL, x > own_x, abs(x - own_x) <= 0.1, g == own_g & x > own_x,
                         s == own_s & k > own_k, x > own_na)
  weights <- rlang::exprs(NULL, exp(-abs(x - own_x)), if_else(k == own_k, 2, 1))
  for (a in amongs) for (w in weights) {
    if (is.null(a) && is.null(w)) next
    go <- abm_go(rlang::inject(abm_match("one_of", among = !!a, weight = !!w)),
                 abm_rules(z ~ coalesce(partner_p, 0L)))
    expect_native_pairs(m, go, paste(deparse1(a), "weight", deparse1(w)))
  }
})

test_that("a missing key joins nobody", {
  m <- abm_setup(abm_agents(n = 4, u = c(1, 2, 3, NA), ref = c(NA, 1, 1, NA), y = 0), seed = 1)
  for (e in c("r", "rust")) {
    withr::local_options(tidyABM.engine = e)
    r <- abm_run(m, abm_go(abm_neighbours(y ~ n(), within = u == own_ref)), ticks = 1,
                 seed = 1, record = "final")
    expect_equal(r$agents$y, c(0, 1, 1, 0))
  }
})

test_that("a complete network lists the pairs as `combn()` does", {
  m <- abm_setup(abm_agents(n = 6, x = 1), network = abm_network("complete"), seed = 1)
  e <- abm_edges(abm_run(m, abm_go(abm_rules(x ~ x)), ticks = 1, seed = 1))
  expect_equal(unname(rbind(e$from, e$to)), utils::combn(6, 2))
})

test_that("list globals are recorded one value per tick", {
  m <- abm_setup(abm_agents(n = 3, x = 1), globals = list(v = list(1:2)), seed = 1)
  f <- function(v) rev(v) # (R's step)
  r <- abm_run(m, abm_go(abm_global(v ~ list(f(v[[1]])))), ticks = 2, seed = 1)
  expect_identical(r$model$v, list(1:2, 2:1, 1:2))
})

test_that("one-sided neighbours and distance costs agree with R", {
  m <- pair_model(90)
  run <- function(go, engine, rng) {
    withr::local_options(tidyABM.engine = engine, tidyABM.rng = rng)
    as.list(abm_run(m, go, ticks = 2, seed = 3)$agents)
  }
  for (w in rlang::exprs(x > own_x, x >= own_x, own_x > x, na <= own_na, x > own_x & l)) {
    for (r in rlang::exprs(sum(x), mean(na, na.rm = TRUE), sum(k), n(), any(l), all(l))) {
      f <- rlang::new_formula(quote(y), r)
      go <- abm_go(rlang::inject(abm_neighbours(!!f, within = !!w)))
      ref <- run(go, "r", "r")
      expect_identical(run(go, "rust", "r"), ref, label = paste(deparse1(r), deparse1(w)))
      expect_equal(run(go, "rust", "fast"), ref, tolerance = 1e-12)
    }
  }
  for (cost in rlang::exprs(abs(x - own_x) + abs(na - own_na), abs(round(x, 1) - own_x),
                            sqrt((x - own_x)^2 + (own_y - y)^2), (y - own_y)^2)) {
    go <- abm_go(rlang::inject(abm_match("nearest", cost = !!cost)),
                 abm_rules(z ~ coalesce(partner_p, 0L)))
    expect_identical(run(go, "rust", "r"), run(go, "r", "r"), label = deparse1(cost))
  }
})
