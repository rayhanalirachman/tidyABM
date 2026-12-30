# The Rust-driven tick loop (full-Rust stages 1-2, R/run-loop.R and
# src/rust/src/runloop.rs): native abm_rules()/abm_global() steps, R steps called
# back, declines replayed on the R path, errors reported as the R engine does.

loop_model <- function() {
  abm_setup(agents = list(a = abm_agents(n = 40, x = ~runif(n), y = 1L, s = "p"),
                          b = abm_agents(n = 25, x = ~runif(n))),
            globals = list(k = 2, tot = 0), seed = 3)
}

loop_stats <- function() {
  s <- .rl_last$stats
  stats::setNames(s, c("native", "declined", "compiled", "r_calls"))
}

test_that("native rules and globals run in the loop and agree with the R engine", {
  go <- abm_go(abm_rules(x ~ x * k + runif(n()), z ~ x > 0.5),
               abm_global(tot ~ sum(x), cnt ~ mean(x)),
               abm_rules(x ~ if_else(z, x - 1, x), .scope = "population"),
               abm_global(tot ~ tot + n()))
  expect_engines_agree(loop_model(), go, ticks = 15, seed = 1, what = "loop")
  run_in("rust", loop_model(), go, ticks = 15, seed = 1)
  st <- loop_stats()
  expect_equal(st[["native"]], 4 * 15)
  expect_equal(st[["declined"]], 0)
  expect_equal(st[["r_calls"]], 0)
})

test_that("R steps between native steps are called back, record and measures as R", {
  m <- loop_model()
  go <- abm_go(abm_rules(x ~ x + 1),
               abm_rules(y ~ y + NROW(x)),                 # not compiled: R
               abm_death(when = x > 30),
               abm_global(tot ~ sum(x)))
  for (rec in list("all", 3L, "final", "globals")) {
    expect_engines_agree(m, go, ticks = 12, seed = 2, record = rec,
                         measures = list(mx = ~max(x)), checks = list(ok = ~tot >= 0),
                         what = paste("mixed, record", rec))
  }$agents
  run_in("rust", m, go, ticks = 12, seed = 2)
  expect_gt(loop_stats()[["r_calls"]], 0)
})

test_that("a declined drawing step is replayed from the saved .Random.seed", {
  m <- abm_setup(agents = abm_agents(n = 30, x = ~runif(n), w = 1L), seed = 4)
  # integer overflow on the third tick: the evaluator declines after drawing
  go <- abm_go(abm_rules(x ~ x + runif(n()), w = w ~ w * 40000L))
  expect_warning(ref <- run_in("r", m, go, ticks = 4, seed = 7), "NA")
  withr::local_seed(1)
  expect_warning(got <- run_in("rust", m, go, ticks = 4, seed = 7), "NA")
  expect_identical(got, ref)
  expect_gt(loop_stats()[["declined"]], 0)
  withr::local_seed(1)
  run_in("r", m, go, ticks = 4, seed = NULL)$agents |> suppressWarnings()
  s_r <- rng_get()
  withr::local_seed(1)
  run_in("rust", m, go, ticks = 4, seed = NULL)$agents |> suppressWarnings()
  expect_identical(rng_get(), s_r)
})

test_that("shapes the loop leaves to R give the R engine's result", {
  m <- loop_model()
  here <- 3
  cases <- list(
    scope   = abm_go(abm_rules(x ~ x + here)),
    match   = abm_go(abm_match(pair = "random"), abm_rules(x ~ x + 1)),
    attrs   = abm_go(abm_rules(x ~ x + 1), abm_rules(x ~ structure(x, u = 1)),
                     abm_rules(x ~ x * 2)),
    by      = abm_go(abm_rules(x ~ mean(x), .by = s)),
    newcol  = abm_go(abm_rules(v ~ x * 2), abm_rules(v ~ v + 1), abm_global(g ~ sum(v)))
  )
  for (nm in names(cases)) {
    expect_engines_agree(m, cases[[nm]], ticks = 5, seed = 3, what = nm)
  }$agents
})

test_that("errors inside the loop are reported as the R engine reports them", {
  m <- loop_model()
  bad <- abm_go(abm_rules(x ~ x + 1), abm_rules(y ~ monney + 1))
  e_r <- tryCatch(run_in("r", m, bad, ticks = 3, seed = 1), error = identity)
  e_s <- tryCatch(run_in("rust", m, bad, ticks = 3, seed = 1), error = identity)
  expect_identical(class(e_s), class(e_r))
  expect_identical(conditionMessage(e_s), conditionMessage(e_r))
  chk <- list(small = ~tot < 5)
  go <- abm_go(abm_global(tot ~ tot + 1))
  e_r <- tryCatch(run_in("r", m, go, ticks = 9, seed = 1, checks = chk), error = identity)
  e_s <- tryCatch(run_in("rust", m, go, ticks = 9, seed = 1, checks = chk), error = identity)
  expect_s3_class(e_s, "tidyABM_check_failed")
  expect_identical(conditionMessage(e_s), conditionMessage(e_r))
  expect_identical(e_s$tick, e_r$tick)
  # a warning raised by an R step reaches the user once
  noisy <- abm_go(abm_rules(x ~ x + 1), abm_rules(y ~ {warning("careful"); y}))
  expect_warning(run_in("rust", m, noisy, ticks = 1, seed = 1), "careful")
})

test_that("several runs and a world per run agree", {
  m <- loop_model()
  go <- abm_go(abm_rules(x ~ x * k), abm_global(tot ~ sum(x)))
  expect_engines_agree(m, go, ticks = 4, params = list(k = c(0.5, 2)), reps = 2,
                       seed = 5, what = "sweep")
  world <- function(k) abm_setup(agents = abm_agents(n = 10, x = ~runif(n)),
                                 globals = list(k = k, tot = 0))
  expect_engines_agree(world, go, ticks = 4, params = list(k = c(1, 3)), seed = 6,
                       what = "world per run")
})

test_that("network neighbours fold natively over several groups, by id", {
  m <- abm_setup(agents = list(cells = abm_agents(x = ~runif(n)),
                               movers = abm_agents(n = 5, x = ~runif(n))),
                 network = abm_network("grid", dims = c(4, 4), on = "cells", torus = TRUE),
                 seed = 9)
  go <- abm_go(abm_neighbours(avg ~ mean(x), tot ~ sum(x)),
               abm_rules(x ~ if_else(is.na(avg), x, (x + avg) / 2)))
  expect_engines_agree(m, go, ticks = 4, seed = 2, what = "two groups, grid on one")
  run_in("rust", m, go, ticks = 4, seed = 2)
  expect_identical(.rl_last$stats[[2]], 0L)
})

test_that("within-neighbour summaries over all pairs at once give R's values", {
  # aggregates of `own_` and `.dist` arguments: evaluated over every pair, then
  # summarised per agent; NA and .5 values reach sum, mean, any and all
  m <- abm_setup(agents = abm_agents(n = 120, v = ~c(NA, round(runif(n - 1), 1)),
                                     g = ~sample(1:2, n, TRUE), s = 0, a = 0, b = NA, c = NA, k = 0L),
                 space = abm_space(type = "continuous", dims = c(10, 10), torus = TRUE),
                 globals = list(r = 1.5, w = 10), seed = 3)
  go <- abm_go(
    abm_neighbours(s ~ sum(.x - own_.x - w * round((.x - own_.x) / w)),
                   a ~ mean(v * .dist, na.rm = TRUE), b ~ any(g == own_g & v > 0.5),
                   c ~ all(.dist < r / 2), k ~ n(),
                   within = .dist <= r & .id != own_.id, .default = 0),
    abm_move(to = offset(0.3, -0.2)))
  expect_engines_agree(m, go, ticks = 4, seed = 2, what = "pair summaries")
  run_in("rust", m, go, ticks = 4, seed = 2)
  expect_identical(.rl_last$stats[[2]], 0L)
})

test_that("grid neighbours whose rules do not read .dist run in the loop (Rebellion)", {
  # the grid index measures `.dist` from cells, so no coordinates are built; the
  # rules' inputs still carry the `.dist` slot of `within` (a panic before)
  m <- abm_setup(
    agents = list(patches = abm_agents(z = 0),
                  people = abm_agents(n = 120, active = ~runif(n) < 0.3),
                  cops = abm_agents(n = 10)),
    space = abm_space(type = "grid", dims = c(15, 15), on = "patches", torus = TRUE),
    globals = list(vision = 3), seed = 1)
  go <- abm_go(
    abm_neighbours(C ~ sum(.group == "cops"), A ~ 1 + sum(.group == "people" & active),
                   within = .group != "patches" & .id != own_.id & .dist <= vision),
    abm_move(to = "random_empty_neighbour", who = c("people", "cops")))
  expect_engines_agree(m, go, ticks = 3, seed = 2, what = "grid neighbours, rules without .dist")
})

test_that("a within-neighbourhood plan is not reused in a world of other dims", {
  # the cached plan held the first world's dims: `.dist` across the torus edge
  # in the second world was measured with them
  world <- function(w) abm_setup(agents = abm_agents(n = 80, v = ~runif(n), s = 0),
                                 space = abm_space(type = "continuous", dims = c(w, w),
                                                   torus = TRUE), seed = 4)
  go <- abm_go(abm_neighbours(s ~ sum(v * .dist), within = .dist <= 1.5 & .id != own_.id,
                              .default = 0))
  run_in("rust", world(12), go, ticks = 1, seed = 1)
  expect_identical(run_in("rust", world(5), go, ticks = 2, seed = 1),
                   run_in("r", world(5), go, ticks = 2, seed = 1))
})

test_that("a continuous move stays native in the next run's new world", {
  # the step's cached plan held the first world's space: later runs declined
  world <- function(s) abm_setup(agents = abm_agents(n = 5, vx = 0.5, vy = -0.3),
                                 space = abm_space(type = "continuous", dims = c(4, 4),
                                                   torus = TRUE), seed = s)
  go <- abm_go(abm_move(to = offset(vx, vy)))
  for (s in 1:2) {
    run_in("rust", world(s), go, ticks = 3, seed = s)
    expect_identical(.rl_last$stats[[2]], 0L)
  }
})

test_that("ticks logged natively (FR9) give R's globals table", {
  m <- abm_setup(agents = abm_agents(n = 20, x = ~runif(n), g = ~sample(1:3, n, TRUE)),
                 globals = list(tot = 0, v = c(1, 2)), seed = 8)
  go <- abm_go(abm_global(tot ~ tot + sum(x)),
               abm_global(by_g ~ sum(x), .by = g),           # a named vector: list cells
               abm_rules(x ~ x * 0.9 + runif(n())))
  for (rec in list("final", "globals", 4L, "all")) {
    expect_engines_agree(m, go, ticks = 9, seed = 2, record = rec, what = paste("FR9", rec))
  }$agents
  later <- abm_go(abm_rules(x ~ x + 1), abm_global(newg ~ if_else(sum(x) > 30, 1, 0)))
  expect_engines_agree(m, later, ticks = 6, seed = 1, record = "final", what = "FR9 later")
})

test_that("a native match handed to an R step survives a garbage collection", {
  # the match table was freed before it was bound: a segfault now and then
  skip_on_cran() # ~5 s
  m <- abm_setup(agents = abm_agents(n = 6, x = ~runif(n)), seed = 1)
  go <- abm_go(abm_match(pair = "random"),
               abm_rules(x ~ vapply(partner_x, function(v) v / 2, 0)))
  ref <- run_in("r", m, go, ticks = 20, seed = 1)
  run_in("rust", m, go, ticks = 1, seed = 1)
  on.exit(gctorture(FALSE))
  gctorture2(50)
  got <- tryCatch(run_in("rust", m, go, ticks = 20, seed = 1), error = identity)
  gctorture(FALSE)
  expect_identical(got, ref)
})

test_that("native steps keep every new R object protected (gctorture)", {
  # ~3 minutes: opt-in (TIDYABM_GCTORTURE=run); found a column left unprotected
  # in the neighbour fold's commit, which freed it now and then under load
  skip_if_not(Sys.getenv("TIDYABM_GCTORTURE") == "run", "gctorture test is opt-in")
  m <- abm_setup(agents = list(a = abm_agents(n = 6, x = ~runif(n), k = ~sample(1:2, n, TRUE)),
                               b = abm_agents(n = 3, x = ~runif(n), k = 1L)),
                 network = abm_network(type = "ring", degree = 2), globals = list(t = 0), seed = 1)
  w <- 2
  go <- abm_go(abm_neighbours(s ~ mean(x), c ~ sum(k)),
               abm_rules(x ~ x * 0.5 + runif(n()) * w, y ~ vapply(x, function(v) v, 0)),
               abm_rules(x ~ x - mean(x), .by = k),
               abm_global(t ~ t + sum(x)))
  ref <- run_in("r", m, go, ticks = 2, seed = 3)
  gctorture(TRUE)
  got <- tryCatch(run_in("rust", m, go, ticks = 2, seed = 3), error = identity)
  gctorture(FALSE)
  expect_identical(got, ref)
  # FR4b: `within` lookups and `.where` neighbours (their own commit paths)
  wm <- abm_setup(agents = list(patches = abm_agents(grass = ~runif(n) < 0.5, food = ~runif(n)),
                               sheep = abm_agents(n = 4, e = 1)),
                 network = abm_network(type = "grid", dims = c(3, 3), on = "patches"), seed = 2)
  go2 <- abm_go(abm_move(along = "patches", to = "random_neighbour", who = "sheep"),
                abm_neighbours(here ~ any(grass), f ~ sum(food), c ~ n(),
                               within = .group == "patches" & .id == own_.cell),
                abm_neighbours(nf ~ sum(food), .where = "north"))
  ref2 <- run_in("r", wm, go2, ticks = 2, seed = 3)
  gctorture(TRUE)
  got2 <- tryCatch(run_in("rust", wm, go2, ticks = 2, seed = 3), error = identity)
  gctorture(FALSE)
  expect_identical(got2, ref2)
  # FR9b: native measures/checks and the stacked recorded ticks
  ms <- list(mx = ~max(x), s = ~sum(x))
  ref3 <- run_in("r", m, go, ticks = 2, seed = 3, record = "all", measures = ms,
                 checks = list(ok = ~all(x > -1e9)))
  gctorture(TRUE)
  got3 <- tryCatch(run_in("rust", m, go, ticks = 2, seed = 3, record = "all", measures = ms,
                          checks = list(ok = ~all(x > -1e9))), error = identity)
  gctorture(FALSE)
  expect_identical(got3, ref3)
  # FR5/FR6: native match (with roles), rules reading the match, death, birth
  mb <- abm_setup(agents = list(a = abm_agents(n = 7, e = ~runif(n, 1, 5), s = ~sample(c("u", "v"), n, TRUE)),
                                b = abm_agents(n = 3, e = 2, s = "u")), seed = 3)
  go4 <- abm_go(abm_match(pair = "random", role = list(g = e > 2, r = TRUE)),
                abm_rules(e ~ e + coalesce(partner_e, 0) / 10, k ~ sum(e)),
                abm_match(pair = "opposite_group", by = s),
                abm_birth(when = e > 3, times = 1, cost = e ~ e / 2, inherit = e ~ e + 0.1),
                abm_death(when = e < 1.5))
  ref4 <- run_in("r", mb, go4, ticks = 2, seed = 3)
  gctorture(TRUE)
  got4 <- tryCatch(run_in("rust", mb, go4, ticks = 2, seed = 3), error = identity)
  gctorture(FALSE)
  expect_identical(got4, ref4)
  # FR7: native move and tell
  mt <- abm_setup(agents = list(patches = abm_agents(grass = ~runif(n) < 0.5, heat = 0),
                                sheep = abm_agents(n = 4, e = ~runif(n))),
                  network = abm_network(type = "grid", dims = c(3, 3), on = "patches", torus = TRUE),
                  seed = 4)
  go5 <- abm_go(abm_move(along = "patches", who = "sheep"),
                abm_move(along = "patches", to = "random_empty_neighbour", who = "sheep"),
                abm_tell(grass ~ FALSE, heat ~ e, to = .cell, when = .group == "sheep", .resolve = "sum"))
  ref5 <- run_in("r", mt, go5, ticks = 2, seed = 3)
  gctorture(TRUE)
  got5 <- tryCatch(run_in("rust", mt, go5, ticks = 2, seed = 3), error = identity)
  gctorture(FALSE)
  expect_identical(got5, ref5)
  # FR8: native sequential (columns of two groups, partner writes, globals, a
  # string column and global, `.order`)
  ms <- abm_setup(agents = list(hh = abm_agents(n = 5, c = ~runif(n, 1, 3), g = 0, s = "x"),
                                firm = abm_agents(n = 2, inv = 4, p = ~runif(n))),
                  globals = list(tot = 0, who = "none"), seed = 5)
  go6 <- abm_go(abm_match(pair = "one_of", eligible = .group == "hh", among = .group == "firm"),
                abm_sequential(g ~ pmin(c, partner_inv), partner_inv ~ partner_inv - g,
                               tot ~ tot + g, who ~ s, s ~ if (g > 1) "y" else who),
                abm_sequential(c ~ c + runif(1), .order = c))
  ref6 <- run_in("r", ms, go6, ticks = 2, seed = 3)
  gctorture(TRUE)
  got6 <- tryCatch(run_in("rust", ms, go6, ticks = 2, seed = 3), error = identity)
  gctorture(FALSE)
  expect_identical(got6, ref6)
  # FR11: a repeat block (match restored on leaving it, native `until`)
  go7 <- abm_go(abm_repeat(abm_match(pair = "random"), abm_rules(x ~ x + 0.1),
                           abm_global(t ~ sum(x)), until = t > 20, max = 3))
  ref7 <- run_in("r", m, go7, ticks = 2, seed = 3)
  gctorture(TRUE)
  got7 <- tryCatch(run_in("rust", m, go7, ticks = 2, seed = 3), error = identity)
  gctorture(FALSE)
  expect_identical(got7, ref7)
  # FR11: a global `.by` (the named vector it builds)
  ky <- 1:2
  go8 <- abm_go(abm_global(s ~ sum(k == .key) + 0.5, .by = ky), abm_global(v ~ .key, .by = ky))
  m8 <- m
  m8$globals$s <- stats::setNames(c(0, 0), 1:2)
  ref8 <- run_in("r", m8, go8, ticks = 2, seed = 3)
  gctorture(TRUE)
  got8 <- tryCatch(run_in("rust", m8, go8, ticks = 2, seed = 3), error = identity)
  gctorture(FALSE)
  expect_identical(got8, ref8)
  # FR12: births attached to the network, births by count, deaths that drop edges
  go9 <- abm_go(abm_birth(when = x > 0.5, links = 2,
                          attach_via = abm_match(pair = "network", from = "parent")),
                abm_birth(n = 2, group = "a", inherit = list(k ~ 1L), attach_via = abm_match(pair = "network")),
                abm_death(when = x < 0.3))
  ref9 <- run_in("r", m, go9, ticks = 2, seed = 3)
  gctorture(TRUE)
  got9 <- tryCatch(run_in("rust", m, go9, ticks = 2, seed = 3), error = identity)
  gctorture(FALSE)
  expect_identical(got9, ref9)
  # FR12: the cross-product within
  go10 <- abm_go(abm_neighbours(c ~ sum(k > 1L), s ~ 1 + sum(x > 0.2), within = abs(x - own_x) < 0.3))
  ref10 <- run_in("r", m, go10, ticks = 2, seed = 3)
  gctorture(TRUE)
  got10 <- tryCatch(run_in("rust", m, go10, ticks = 2, seed = 3), error = identity)
  gctorture(FALSE)
  expect_identical(got10, ref10)
  # FR13: match nearest; network any()/all()
  go11 <- abm_go(abm_match(pair = "nearest", by = x), abm_rules(s ~ coalesce(partner_x, 0)),
                 abm_neighbours(h ~ any(x > 0.5), a ~ all(k > 1L)))
  ref11 <- run_in("r", m, go11, ticks = 2, seed = 3)
  gctorture(TRUE)
  got11 <- tryCatch(run_in("rust", m, go11, ticks = 2, seed = 3), error = identity)
  gctorture(FALSE)
  expect_identical(got11, ref11)
  # FR13: moves along a heading
  go12 <- abm_go(abm_move(along = "patches", who = "sheep", direction = 1L, avoid_occupied = TRUE))
  ref12 <- run_in("r", mt, go12, ticks = 2, seed = 3)
  gctorture(TRUE)
  got12 <- tryCatch(run_in("rust", mt, go12, ticks = 2, seed = 3), error = identity)
  gctorture(FALSE)
  expect_identical(got12, ref12)
  # FR14: abm_draw + network-view abm_neighbours (own_, edge draws, na.rm)
  go13 <- abm_go(abm_draw(w ~ runif(n()), .each = "endpoint"),
                 abm_neighbours(c ~ sum(w < own_x), b ~ sum(w_back < x),
                                p ~ mean(k == own_k, na.rm = TRUE), d ~ n()))
  ref13 <- run_in("r", m, go13, ticks = 2, seed = 3)
  gctorture(TRUE)
  got13 <- tryCatch(run_in("rust", m, go13, ticks = 2, seed = 3), error = identity)
  gctorture(FALSE)
  expect_identical(got13, ref13)
  # FR14: uphill/downhill moves with range/axes_only/avoid_occupied and draws
  go14 <- abm_go(abm_move(along = "patches", who = "sheep",
                          to = uphill(if_else(grass, 1, 0) + runif(n())),
                          range = 2, axes_only = TRUE, avoid_occupied = TRUE),
                 abm_move(along = "patches", who = "sheep", to = downhill(heat + own_e)))
  ref14 <- run_in("r", mt, go14, ticks = 2, seed = 3)
  gctorture(TRUE)
  got14 <- tryCatch(run_in("rust", mt, go14, ticks = 2, seed = 3), error = identity)
  gctorture(FALSE)
  expect_identical(got14, ref14)
  # FR15a: nearest+cost match, tell(.resolve = "collect"), network link/unlink
  m15 <- abm_setup(agents = list(c = abm_agents(n = 4, v = ~runif(n), inbox = ~vector("list", n)),
                                 p = abm_agents(n = 6, v = ~runif(n))),
                   network = abm_network(type = "empty"), seed = 6)
  go15 <- abm_go(
    abm_match(pair = "nearest", cost = abs(v - own_v),
              eligible = .group == "p", among = .group == "c"),
    abm_tell(inbox ~ .id, to = .partner, when = !is.na(.partner), .resolve = "collect"),
    abm_link(),
    abm_match(pair = "random", size = 3),
    abm_link(),
    abm_match(pair = "network"),
    abm_unlink())
  ref15 <- run_in("r", m15, go15, ticks = 2, seed = 3)
  gctorture(TRUE)
  got15 <- tryCatch(run_in("rust", m15, go15, ticks = 2, seed = 3), error = identity)
  gctorture(FALSE)
  expect_identical(got15, ref15)
  # FR15b: relations in abm_sequential() and abm_pairs()
  m15b <- abm_setup(
    agents = list(b = abm_agents(n = 4, w = 2, g = 0), s = abm_agents(n = 2, inv = 5)),
    relations = list(rel = abm_relation(data.frame(from = 1:4, to = c(5L, 5L, 6L, 6L)), u = 0L)),
    seed = 4)
  go15b <- abm_go(
    abm_rules(w ~ 2, g ~ 0, .scope = "population"),
    abm_match(pair = "one_of", eligible = .group == "b", among = .rel),
    abm_sequential(g ~ pmin(w, partner_inv), partner_inv ~ partner_inv - g,
                   rel_u ~ rel_u + as.integer(g < w)),
    abm_pairs(via = "rel", u ~ u + 1L, .when = from_w > 0))
  ref15b <- run_in("r", m15b, go15b, ticks = 2, seed = 4)
  gctorture(TRUE)
  got15b <- tryCatch(run_in("rust", m15b, go15b, ticks = 2, seed = 4), error = identity)
  gctorture(FALSE)
  expect_identical(got15b, ref15b)

  # Tier 1: tell(to = "neighbours", .resolve = "max"), multi-match equijoin, rbinom/ifelse
  mt1 <- abm_setup(
    agents = list(
      firms = abm_agents(n = 3, score = 0),
      workers = abm_agents(n = 6, employer = ~c(1L, 1L, 2L, 2L, NA_integer_, 1L), score = 0)
    ),
    network = abm_network(type = "ring", degree = 2),
    seed = 5)
  got1_go <- abm_go(
    abm_rules(score ~ ifelse(rbinom(n(), 2, 0.5) > 0L, 1, 0), .scope = "population"),
    abm_neighbours(n_emp ~ n(), within = employer == own_.id),
    abm_tell(score ~ score + 1, to = "neighbours", .resolve = "max")
  )
  reft1 <- run_in("r", mt1, got1_go, ticks = 2, seed = 5)
  gctorture(TRUE)
  gott1 <- tryCatch(run_in("rust", mt1, got1_go, ticks = 2, seed = 5), error = identity)
  gctorture(FALSE)
  expect_identical(gott1, reft1)

  # Grammar refinements: .tick, cell_<col>, .cost, when=, range=, random_empty/cell,
  # offset/forward, tell(add, .order, via), neighbours(.default, via), draw(via),
  # birth(random_edge, group=), sequential(when, population), abm_run(until=)
  mg <- abm_setup(
    agents = list(
      patches = abm_agents(food = ~seq_len(n) %% 4L, chem = 0, e = 0),
      bugs = abm_agents(n = 4, e = ~seq_len(n) * 1.5, vis = c(1L, 2L, 1L, 2L),
                        jailed = c(TRUE, FALSE, FALSE, FALSE), pri = ~seq_len(n), msg = 0, d = 0)
    ),
    space = abm_space(type = "grid", dims = c(3, 3), diagonals = FALSE, on = "patches"),
    network = abm_network(type = "manual", edges = data.frame(from = 10L, to = 11L)),
    globals = list(st = 0L),
    seed = 7
  )
  gog <- abm_go(
    abm_rules(e ~ e + cell_food * 0.1 + .tick * 0.01, when = !jailed),
    abm_move(to = uphill(food), who = "bugs", range = vis, axes_only = TRUE,
             avoid_occupied = TRUE, when = !jailed),
    abm_move(to = "random_empty", who = "bugs", when = !jailed),
    abm_tell(chem ~ 1, to = .cell, when = .group == "bugs", .resolve = "add"),
    abm_tell(msg ~ e, to = "neighbours", via = "network", .order = pri, .resolve = "first"),
    abm_draw(w ~ runif(n()), via = "space"),
    abm_neighbours(sp_nb ~ sum(food), via = "space", .default = -1L),
    abm_match(pair = "nearest", coords = e, eligible = .group == "bugs", among = .group == "bugs"),
    abm_rules(d ~ .cost),
    abm_sequential(e ~ e + cell_food * 0.1, when = .group == "bugs" & !jailed, .scope = "population"),
    abm_birth(n = 1, group = "bugs", attach = "random_edge", links = 1),
    abm_global(st ~ .tick)
  )
  refg <- run_in("r", mg, gog, ticks = 3, seed = 6, until = ~.tick >= 2L)
  gctorture(TRUE)
  gotg <- tryCatch(run_in("rust", mg, gog, ticks = 3, seed = 6, until = ~.tick >= 2L), error = identity)
  gctorture(FALSE)
  expect_identical(gotg, refg)

  mc <- abm_setup(
    agents = abm_agents(n = 4, vx = 0.5, vy = -0.3, hd = 0.5, act = c(TRUE, FALSE, TRUE, FALSE)),
    space = abm_space(type = "continuous", dims = c(4, 4), torus = c(TRUE, FALSE)),
    seed = 2
  )
  goc <- abm_go(abm_move(to = offset(vx, vy), when = act),
                abm_move(to = forward(0.4, hd), when = !act))
  refc <- run_in("r", mc, goc, ticks = 2, seed = 4)
  gctorture(TRUE)
  gotc <- tryCatch(run_in("rust", mc, goc, ticks = 2, seed = 4), error = identity)
  gctorture(FALSE)
  expect_identical(gotc, refc)

  # Wave 2: .dist + bucketing, double pair-view mean, 2-D/torus nearest, weighted one_of
  md <- abm_setup(
    agents = abm_agents(n = 70, w = ~seq_len(n) * 1.11, nb_w = 0, d = 0, p = 0),
    space = abm_space(type = "continuous", dims = c(12, 12), torus = TRUE),
    globals = list(r = 3),
    seed = 8
  )
  god <- abm_go(
    abm_neighbours(nb_w ~ mean(w), within = .dist <= r & .id != own_.id, .default = 0),
    abm_match(pair = "nearest"),
    abm_rules(d ~ .cost),
    abm_match(pair = "nearest", coords = c(.x, .y)),
    abm_rules(d ~ d + .cost),
    abm_match(pair = "nearest", cost = .dist + 0.01 * w),
    abm_rules(d ~ d + .cost),
    abm_match(pair = "one_of", weight = w),
    abm_rules(p ~ partner_w)
  )
  refd <- run_in("r", md, god, ticks = 2, seed = 8)
  gctorture(TRUE)
  gotd <- tryCatch(run_in("rust", md, god, ticks = 2, seed = 8), error = identity)
  gctorture(FALSE)
  expect_identical(gotd, refd)

  # Wave 2: relation link/unlink/rules/neighbours/match + death pruning relations
  mr <- abm_setup(
    agents = list(b = abm_agents(n = 5, w = ~seq_len(n), avg_u = 0, tgt = c(6L, 7L, 6L, 7L, 6L)),
                  s = abm_agents(n = 2, p = c(1, 2))),
    relations = list(rel = abm_relation(data.frame(from = 1:3, to = c(6L, 6L, 7L), u = c(1, 2, 3)), u = 0)),
    seed = 9
  )
  gor <- abm_go(
    abm_match(pair = "one_of", eligible = .group == "b", among = .rel),
    abm_rules(rel_u ~ rel_u + 1, w ~ w + coalesce(rel_u, 0)),
    abm_neighbours(avg_u ~ mean(rel_u), within = .rel, .default = 0),
    abm_link(via = "rel", to = tgt, when = .group == "b" & w > 3, u ~ 5),
    abm_unlink(via = "rel", when = rel_u > 5),
    abm_death(when = .group == "b" & .id == 1L)
  )
  refr <- run_in("r", mr, gor, ticks = 2, seed = 9)
  gctorture(TRUE)
  gotr <- tryCatch(run_in("rust", mr, gor, ticks = 2, seed = 9), error = identity)
  gctorture(FALSE)
  expect_identical(gotr, refr)
})

test_that("FR9b: measures and checks compiled natively give R's tables and errors", {
  m <- abm_setup(agents = list(a = abm_agents(n = 20, x = ~runif(n)), b = abm_agents(n = 5, x = 1)),
                 globals = list(tot = 0), seed = 3)
  go <- abm_go(abm_rules(x ~ x * 1.1), abm_global(tot ~ sum(x)))
  ms <- list(mx = ~max(x), tot2 = ~tot * 2, n = ~n(), q = ~quantile(x, 0.5))
  ck <- list(pos = ~all(x > 0), small = ~tot < 1e6)
  for (rec in list("final", "globals", 3L)) {
    expect_engines_agree(m, go, ticks = 8, seed = 1, record = rec, measures = ms, checks = ck,
                         what = paste("FR9b", rec))
  }$agents
  fails <- list(late = ~tot < 30)
  err <- function(e) tryCatch(run_in(e, m, go, ticks = 20, seed = 1, record = "final",
                                     checks = fails), error = identity)
  a <- err("rust"); b <- err("r")
  expect_identical(conditionMessage(a), conditionMessage(b))
  expect_identical(class(a), class(b))
  expect_identical(a$tick, b$tick)
})

test_that("measures R cannot hand over do not take the native ones with them", {
  m <- abm_setup(agents = list(a = abm_agents(n = 20, x = ~runif(n)), b = abm_agents(n = 5, x = 1)),
                 globals = list(tot = 0), seed = 3)
  go <- abm_go(abm_rules(x ~ x * 1.1), abm_global(tot ~ sum(x)))
  gini <- function(v) sum(abs(outer(v, v, "-"))) / (2 * length(v)^2 * mean(v))
  noisy <- function(v) {
    if (sum(v) > 30) warning("big ", round(sum(v)))
    mean(v)
  }
  ms <- list(mx = ~max(x), g = ~gini(x), tot2 = ~tot * 2, dr = ~runif(1) + tot, nz = ~noisy(x),
             mat = ~matrix(sum(x)), d = ~as.Date(19000) + n(), n = ~n())
  warns <- function(e, ...) {
    w <- character()
    withCallingHandlers(run_in(e, ...), warning = function(c) {
      w <<- c(w, conditionMessage(c))
      invokeRestart("muffleWarning")
    })
    w
  }
  for (bar in c(FALSE, TRUE)) {
    suppressWarnings(expect_engines_agree(m, go, ticks = 10, seed = 1, measures = ms,
                                          checks = list(ok = ~tot < 1e6), progress = bar,
                                          what = paste("mixed measures, bar", bar)))
  }
  expect_identical(warns("rust", m, go, ticks = 10, seed = 1, measures = ms),
                   warns("r", m, go, ticks = 10, seed = 1, measures = ms))
  # after tick 0 R evaluates only the measures that do not compile, or draw
  seen <- character()
  mr <- measure_row
  local_mocked_bindings(measure_row = function(quos, ...) {
    seen <<- c(seen, names(quos))
    mr(quos, ...)
  })
  suppressWarnings(run_in("rust", m, go, ticks = 10, seed = 1, measures = ms))
  expect_identical(unique(seen[-seq_along(ms)]), c("g", "dr", "nz", "mat", "d"))
  # in a run of one or two ticks R takes the whole mix
  seen <- character()
  suppressWarnings(run_in("rust", m, go, ticks = 2, seed = 1, measures = ms))
  expect_identical(seen, rep(names(ms), 3))
  stopper <- function(t) if (t > 40) stop("too big at ", round(t)) else t
  lenbad <- function(x, t) if (t > 35) x else sum(x)
  for (ms2 in list(list(mx = ~max(x), s = ~stopper(tot), dr = ~runif(1)),
                   list(mx = ~max(x), lb = ~lenbad(x, tot)))) {
    got <- lapply(c("r", "rust", "both"), function(e) {
      withr::local_seed(4)
      x <- tryCatch(run_in(e, m, go, ticks = 30, measures = ms2), error = identity)
      list(class(x), conditionMessage(x), rng_get())
    })
    expect_identical(got[[2]], got[[1]])
    expect_identical(got[[3]], got[[1]])
  }
  # an R measure sees the tick it closes
  id <- function(v) v
  expect_engines_agree(m, go, ticks = 6, seed = 1, measures = list(a = ~sum(x), b = ~id(.tick)),
                       what = "R measure reading .tick")
  # what an R measure changes outside the state, a later measure or a check reads
  k <- 1
  bump <- function() {
    k <<- k + 1
    k
  }
  orders <- list(list(list(b = ~bump(), a = ~sum(x) * k), NULL),
                 list(list(a = ~sum(x) * k, b = ~bump()), NULL),
                 list(list(b = ~bump(), a = ~sum(x)), list(ok = ~k < 5)))
  for (o in orders) {
    got <- lapply(c("r", "rust"), function(e) {
      k <<- 1
      tryCatch(run_in(e, m, go, ticks = 6, seed = 1, measures = o[[1]], checks = o[[2]]),
               error = conditionMessage)
    })
    expect_identical(got[[2]], got[[1]])
  }
  q <- function(...) lapply(list(...), rlang::as_quosure)
  # (`tot` a global, `x` a column: they hide the environment's names)
  x <- 1
  tot <- 1
  expect_identical(rl_measures_native(q(a = ~sum(x) * k, g = ~gini(x), b = ~sum(x) * k,
                                        c = ~max(x * tot)), NULL, m),
                   c(TRUE, FALSE, FALSE, TRUE))
  expect_identical(rl_measures_native(q(g = ~gini(x), c = ~max(x)), q(ok = ~k > 0), m),
                   c(FALSE, FALSE))
})

test_that("abm_repeat() blocks run inside the loop, natively where their steps are", {
  m <- abm_setup(agents = abm_agents(n = 30, x = ~runif(n), k = 0L), globals = list(tot = 0),
                 seed = 2)
  cases <- list(
    until   = abm_go(abm_repeat(abm_rules(x ~ x * 0.9 + runif(n()) * 0.1),
                                abm_global(tot ~ sum(x)), until = tot < 10, max = 20),
                     abm_rules(k ~ k + 1L)),
    no_until = abm_go(abm_repeat(abm_rules(x ~ x + 1), max = 3)),
    # a match made inside the block does not escape it; `until` reads the
    # standing match (the R callback)
    match   = abm_go(abm_match(pair = "random"),
                     abm_repeat(abm_match(pair = "random"),
                                abm_rules(x ~ x + coalesce(partner_x, 0) / 10),
                                until = any(x > 3), max = 5),
                     abm_rules(x ~ x + coalesce(partner_x, 0))),
    nested  = abm_go(abm_repeat(abm_repeat(abm_rules(x ~ x + 0.1), until = mean(x) > 1, max = 4),
                                abm_global(tot ~ tot + 1), until = tot > 6, max = 3)),
    # an R step inside the block
    r_step  = abm_go(abm_repeat(abm_rules(x ~ vapply(x, function(v) v + 1, 0)),
                                abm_global(tot ~ sum(x)), until = tot > 100, max = 9)),
    # an R step immediately before a block end whose `until` stays on R (Slot::Never
    # on the end marker must never be swallowed into the R segment on pass 2+)
    r_end   = abm_go(abm_repeat(abm_rules(k ~ k + 1L),
                                abm_rules(x ~ vapply(x, function(v) v + 0.5, 0)),
                                until = any(x > 2), max = 5))
  )
  for (nm in names(cases)) {
    expect_engines_agree(m, cases[[nm]], ticks = 4, seed = 1, what = paste("repeat", nm))
    expect(.rl_last$stats[[1]] > 0, paste("repeat", nm, "ran no native step"))
  }
  # errors: `until` of the wrong shape, a missing name in `until`, in a step of
  # the block, in a nested block's `until`
  bad <- list(abm_go(abm_repeat(abm_rules(x ~ x + 1), until = x > 2, max = 3)),
              abm_go(abm_repeat(abm_rules(x ~ x + 1), until = nope > 2, max = 3)),
              abm_go(abm_rules(x ~ x), abm_repeat(abm_rules(x ~ x + nope), max = 3)),
              abm_go(abm_repeat(abm_repeat(abm_rules(x ~ x), until = nope > 1, max = 2), max = 2)))
  for (go in bad) {
    err <- function(e) tryCatch(run_in(e, m, go, ticks = 2, seed = 1), error = identity)
    a <- err("rust"); b <- err("r")
    expect_identical(conditionMessage(a), conditionMessage(b))
    expect_identical(class(a), class(b))
  }
})

test_that("Phase 1: grid CSR, fused own_ comparisons (Int/Dbl/Str with NA), and chunked pairs agree", {
  # 1. Grid CSR + fused micro-ops across torus & non-torus, multiple agents per cell, NAs, cand_rest
  for (tor in c(FALSE, TRUE)) {
    mg <- abm_setup(
      agents = abm_agents(
        n = 140,
        gi = ~c(NA_integer_, sample(1:3, n - 1, TRUE)),
        gd = ~c(NA_real_, round(runif(n - 1), 0)),
        gs = ~c(NA_character_, sample(c("a", "b"), n - 1, TRUE)),
        active = ~c(TRUE, runif(n - 1) > 0.2),
        cnt = 0L, si = 0L, mi = 0, md = 0, as1 = NA, al1 = NA, si_narm = 0L,
        at = ~sample.int(100, n, replace = TRUE)
      ),
      space = abm_space(type = "grid", dims = c(10, 10), torus = tor),
      seed = 11
    )
    go_g <- abm_go(
      abm_neighbours(
        cnt ~ n(),
        si ~ sum(gi == own_gi),
        si_narm ~ sum(gi == own_gi, na.rm = TRUE),
        mi ~ mean(gi != own_gi),
        md ~ mean(gd == own_gd, na.rm = TRUE),
        as1 ~ any(gs == own_gs),
        al1 ~ all(gs != own_gs, na.rm = TRUE),
        within = .dist <= 1.5 & active & .id != own_.id,
        .default = 0
      )
    )
    expect_engines_agree(mg, go_g, ticks = 2, seed = 5, what = paste("grid csr fused torus=", tor))
    run_in("rust", mg, go_g, ticks = 2, seed = 5)
    expect_identical(.rl_last$stats[[2]], 0L)
  }

  # 2. Small torus grid where 2 * ri + 1 >= w (must fall back cleanly, no duplicate cells)
  ms <- abm_setup(
    agents = abm_agents(n = 80, g = ~sample(1:2, n, TRUE), s = 0L, k = 0L,
                        at = ~sample.int(25, n, replace = TRUE)),
    space = abm_space(type = "grid", dims = c(5, 5), torus = TRUE),
    seed = 7
  )
  go_s <- abm_go(abm_neighbours(s ~ sum(g == own_g), k ~ n(),
                                within = .dist < 2.5 & .id != own_.id, .default = 0L))
  expect_engines_agree(ms, go_s, ticks = 2, seed = 3, what = "small torus grid fallback")

  # 3. Continuous chunked pair_mode (> 4096 pairs) with shared CSE subexpressions
  mc <- abm_setup(
    agents = abm_agents(n = 260, vx = ~runif(n), vy = ~runif(n),
                        nb = 0L, cx = 0, sx = 0, mx = 0),
    space = abm_space(type = "continuous", dims = c(20, 20), torus = TRUE),
    globals = list(w = 20, r = 4.5, sep = 1.5),
    seed = 13
  )
  go_c <- abm_go(
    abm_neighbours(
      nb ~ n(),
      cx ~ sum(.x - own_.x - w * round((.x - own_.x) / w)),
      sx ~ sum((.dist < sep) * -(.x - own_.x - w * round((.x - own_.x) / w))),
      mx ~ sum(vx),
      within = .dist <= r & .id != own_.id,
      .default = 0
    )
  )
  expect_engines_agree(mc, go_c, ticks = 2, seed = 9, what = "chunked pair_mode >4096")
  run_in("rust", mc, go_c, ticks = 2, seed = 9)
  expect_identical(.rl_last$stats[[2]], 0L)
})

test_that("Phase 2: RunLoop rebind, schema_key, value space check, and re-entrancy are sound", {
  # 1. Reusing the same `go` across multiple runs of the same schema skips recompilation
  m1 <- abm_setup(
    agents = abm_agents(n = 25, x = ~runif(n), vx = 0.2, vy = 0.1),
    space = abm_space("continuous", dims = c(10, 10), torus = TRUE),
    globals = list(step_k = 1),
    seed = 1
  )
  go_mv <- abm_go(
    abm_rules(x ~ x + step_k),
    abm_move(to = offset(vx, vy))
  )
  r_first <- run_in("rust", m1, go_mv, ticks = 2, seed = 10)
  expect_gt(.rl_last$stats[[3]], 0L)
  r_second <- run_in("rust", m1, go_mv, ticks = 2, seed = 10)
  expect_identical(.rl_last$stats[[3]], 0L)
  expect_identical(r_first$agents, r_second$agents)

  # 2. Uncached continuous space (different SEXP pointer, identical value) does not decline
  m1_copy <- m1
  m1_copy$space <- structure(
    list(type = "continuous", dims = c(10, 10), diagonals = NULL, torus = c(TRUE, TRUE), on = NULL),
    class = "abm_space"
  )
  expect_engines_agree(m1_copy, go_mv, ticks = 2, seed = 10, what = "value-equal continuous space")
  run_in("rust", m1_copy, go_mv, ticks = 2, seed = 10)
  expect_identical(.rl_last$stats[[2]], 0L)

  # 3. Same `go` across a different space size, column type, and function global
  m2 <- abm_setup(
    agents = abm_agents(n = 15, x = ~seq_len(n), vx = -0.3, vy = 0.4, extra = 1L),
    space = abm_space("continuous", dims = c(25, 25), torus = c(TRUE, FALSE)),
    globals = list(step_k = 2L),
    seed = 2
  )
  expect_engines_agree(m2, go_mv, ticks = 2, seed = 11, what = "different dims and column types")
  # Re-run m1 with measures, checks, and until changing between calls
  expect_engines_agree(m1, go_mv, ticks = 3, seed = 10,
                       measures = list(mx = ~mean(x)),
                       checks = list(pos = ~all(vx > 0)),
                       until = ~mean(x) > 100,
                       what = "rebound with measures/checks/until")
  expect_engines_agree(m1, go_mv, ticks = 2, seed = 10,
                       measures = list(vx_sum = ~sum(vx)),
                       what = "rebound with different measures")

  # 4. Same `go` across different lattice dimensions and globals
  go_lat <- abm_go(abm_move(to = "random_neighbour"))
  ml1 <- abm_setup(agents = abm_agents(n = 12), space = abm_space("grid", dims = c(5, 5), torus = FALSE), seed = 1)
  ml2 <- abm_setup(agents = abm_agents(n = 12), space = abm_space("grid", dims = c(8, 8), torus = TRUE), seed = 2)
  expect_engines_agree(ml1, go_lat, ticks = 2, seed = 4, what = "lattice 5x5")
  expect_engines_agree(ml2, go_lat, ticks = 2, seed = 4, what = "lattice 8x8")

  # 5. Re-entrancy: an R measure calls abm_run with the same `go` mid-run
  go_re <- abm_go(abm_rules(x ~ x + 1L))
  mr <- abm_setup(agents = abm_agents(n = 5, x = 0L), seed = 1)
  inner_res <- NULL
  outer_res <- run_in("rust", mr, go_re, ticks = 2, seed = 1,
                      measures = list(nest = ~{
                        inner_res <<- run_in("rust", mr, go_re, ticks = 1, seed = 1)$agents$x
                        mean(x)
                      }))
  expect_identical(inner_res, c(rep(0L, 5), rep(1L, 5)))
  expect_equal(outer_res$model$nest, c(0, 1, 2))
})

test_that("Phase 3: group-pruned match, O(M) integer .by partition, and NativeMatch agree", {
  # 1. Scoped & nested opposite_group with 1v1, 1vN, single-side, and NA integer keys + group pruning
  m <- abm_setup(
    agents = list(
      patches = abm_agents(n = 40, loc = ~seq_len(n), grown = ~c(rep(TRUE, 25), rep(FALSE, 15))),
      sheep   = abm_agents(n = 30, loc = ~c(NA_integer_, rep(1:3, each = 5), sample(4:30, 14, TRUE)),
                           energy = 10, tag = ~seq_len(n)),
      wolves  = abm_agents(n = 15, loc = ~c(1L, 1L, 2L, sample(3:30, 12, TRUE)),
                           energy = 20, tag = ~seq_len(n) + 100L)
    ),
    seed = 21
  )
  go_nested <- abm_go(
    abm_match(
      pair = "opposite_group", sides = .group, .by = loc,
      eligible = .group == "sheep" | (.group == "patches" & grown),
      abm_rules(energy ~ energy + 5, when = .group == "sheep" & !is.na(.partner)),
      abm_match(
        pair = "opposite_group", sides = .group, .by = loc,
        eligible = .group %in% c("wolves", "sheep"),
        abm_rules(energy ~ energy + partner_tag, when = .group == "wolves" & !is.na(.partner)),
        abm_death(when = .group == "sheep" & !is.na(.partner))
      ),
      abm_rules(grown ~ FALSE, when = .group == "patches" & !is.na(.partner))
    )
  )
  expect_engines_agree(m, go_nested, ticks = 3, seed = 7, what = "nested scoped opposite_group + NativeMatch")

  # 2. Native match followed by R-fallback step (materialize_match) and native step after
  r_bump <- function(x, p) x + ifelse(is.na(p), 0, 1)
  go_mixed <- abm_go(
    abm_match(pair = "opposite_group", sides = .group, .by = loc,
              eligible = .group %in% c("wolves", "sheep")),
    abm_rules(energy ~ r_bump(energy, .partner), when = .group == "wolves"),
    abm_rules(energy ~ energy + 1, when = .group == "sheep" & !is.na(.partner))
  )
  expect_engines_agree(m, go_mixed, ticks = 2, seed = 12, what = "NativeMatch materialized to R step")

  # 3. one_of without among must NOT prune non-eligible candidate groups
  go_oneof <- abm_go(
    abm_match(pair = "one_of", eligible = .group == "wolves"),
    abm_rules(energy ~ energy + partner_energy, when = .group == "wolves" & !is.na(.partner))
  )
  expect_engines_agree(m, go_oneof, ticks = 2, seed = 15, what = "one_of without among keeps all candidate groups")
})

test_that("Phase 4: CSR bounded-grid moves, FreeSet, selective sync, and single-pass birth agree", {
  # 1. Bounded grid (torus = FALSE): variable corner/edge/interior degrees for random_neighbour & random_empty_neighbour
  mb <- abm_setup(
    agents = abm_agents(n = 40),
    space = abm_space("grid", dims = c(5, 5), torus = FALSE),
    seed = 31
  )
  go_rn <- abm_go(abm_move(to = "random_neighbour"))
  expect_engines_agree(mb, go_rn, ticks = 5, seed = 8, what = "bounded grid random_neighbour CSR")
  run_in("rust", mb, go_rn, ticks = 5, seed = 8)
  expect_identical(loop_stats()[["declined"]], 0L)

  mb_avoid <- abm_setup(
    agents = abm_agents(n = 18),
    space = abm_space("grid", dims = c(5, 5), torus = FALSE),
    seed = 32
  )
  go_ren <- abm_go(abm_move(to = "random_empty_neighbour"))
  expect_engines_agree(mb_avoid, go_ren, ticks = 5, seed = 9, what = "bounded grid random_empty_neighbour CSR")
  run_in("rust", mb_avoid, go_ren, ticks = 5, seed = 9)
  expect_identical(loop_stats()[["declined"]], 0L)

  # 2. Multi-block FreeSet (> 1024 cells) random_empty with when =
  ml_empty <- abm_setup(
    agents = abm_agents(n = 1800, happy = ~runif(n) > 0.4),
    space = abm_space("grid", dims = c(50, 50), torus = TRUE),
    seed = 33
  )
  go_empty <- abm_go(
    abm_move(to = "random_empty", when = !happy),
    abm_rules(happy ~ runif(n()) > 0.3)
  )
  expect_engines_agree(ml_empty, go_empty, ticks = 4, seed = 11, what = "multi-block FreeSet random_empty")
  run_in("rust", ml_empty, go_empty, ticks = 4, seed = 11)
  expect_identical(loop_stats()[["declined"]], 0L)

  # 3. Multi-group selective .x/.y sync: rule moves wolves via .cell (R step), then sheep move natively
  m_mg <- abm_setup(
    agents = list(
      sheep  = abm_agents(n = 25),
      wolves = abm_agents(n = 15)
    ),
    space = abm_space("grid", dims = c(6, 6), torus = FALSE),
    seed = 34
  )
  go_mg <- abm_go(
    abm_rules(.cell ~ if_else(.cell < 36L, .cell + 1L, 1L), when = .group == "wolves"),
    abm_move(to = "random_neighbour", who = "sheep")
  )
  expect_engines_agree(m_mg, go_mg, ticks = 4, seed = 13, what = "multi-group selective .x/.y sync")

  # 4. Single-pass abm_birth with times, cost (including Int -> Dbl promotion), and inherit
  m_birth <- abm_setup(
    agents = abm_agents(n = 20, energy = 10L, tag = ~paste0("a", seq_len(n)), gen = 1L),
    seed = 35
  )
  go_birth <- abm_go(
    abm_birth(
      when = energy >= 8,
      times = 2L,
      cost = energy ~ energy / 2,
      inherit = gen ~ gen + 1L
    )
  )
  expect_engines_agree(m_birth, go_birth, ticks = 3, seed = 14, what = "abm_birth cost promotion + inherit")
  run_in("rust", m_birth, go_birth, ticks = 3, seed = 14)
  expect_identical(loop_stats()[["declined"]], 0L)
})

test_that("Phase 5: known_bare safety, lazy ctx/seed, two_group match, and GridCsr cell_vals agree", {
  # 1. Attributed (factor) column & attributed global must NOT be mis-classified by known_bare
  m_attr <- abm_setup(
    agents = abm_agents(
      n = 30,
      x = ~seq_len(n) + 0.0,
      grp = ~factor(rep(c("a", "b", "c"), 10)),
      y = ~seq_len(n)
    ),
    globals = list(k = structure(2, custom = "meta")),
    seed = 41
  )
  go_attr <- abm_go(
    abm_rules(x ~ x + 1),
    abm_rules(y ~ y + k)
  )
  expect_engines_agree(m_attr, go_attr, ticks = 4, seed = 1, what = "attributed column + global known_bare false")

  # 2. Drawing step succeeding on ticks 1-2 then declining mid-run (lazy cur_st & save_seed restore)
  m_decl <- abm_setup(agents = abm_agents(n = 30, x = ~runif(n), w = 1L), seed = 42)
  go_decl <- abm_go(
    abm_rules(x ~ x + 0.1),
    abm_rules(x ~ x + runif(n()), w = w ~ w * 40000L)
  )
  expect_warning(ref_d <- run_in("r", m_decl, go_decl, ticks = 4, seed = 7), "NA")
  withr::local_seed(1)
  expect_warning(got_d <- run_in("rust", m_decl, go_decl, ticks = 4, seed = 7), "NA")
  expect_identical(got_d, ref_d)
  expect_gt(loop_stats()[["declined"]], 0L)
  withr::local_seed(1)
  run_in("r", m_decl, go_decl, ticks = 4, seed = NULL)$agents |> suppressWarnings()
  s_r <- rng_get()
  withr::local_seed(1)
  run_in("rust", m_decl, go_decl, ticks = 4, seed = NULL)$agents |> suppressWarnings()
  expect_identical(rng_get(), s_r)

  # 3. Two-group opposite_group by .group + integer .by (reverse ASCII group names, compound elig, 1-side empty, dbl fallback)
  m_tg <- abm_setup(
    agents = list(
      zeta  = abm_agents(n = 35, loc = ~c(1:10, sample(1:20, 25, TRUE)), loc_d = ~as.double(loc),
                         score = ~seq_len(n), energy = 10, hit = 0L),
      alpha = abm_agents(n = 30, loc = ~c(1:10, sample(1:20, 20, TRUE)), loc_d = ~as.double(loc),
                         flag = ~rep(c(TRUE, FALSE), 15), energy = 5, hit = 0L)
    ),
    seed = 43
  )
  go_tg_const <- abm_go(
    abm_match(pair = "opposite_group", sides = .group, .by = loc,
              abm_rules(hit ~ hit + 1L, when = !is.na(.partner)))
  )
  expect_engines_agree(m_tg, go_tg_const, ticks = 3, seed = 21, what = "two_group always-true reverse ASCII")
  run_in("rust", m_tg, go_tg_const, ticks = 3, seed = 21)
  expect_identical(loop_stats()[["declined"]], 0L)

  go_tg_comp <- abm_go(
    abm_match(pair = "opposite_group", sides = .group, .by = loc,
              eligible = (.group == "zeta" & score > 5) | (.group == "alpha" & flag),
              abm_rules(energy ~ energy + 2, when = !is.na(.partner)))
  )
  expect_engines_agree(m_tg, go_tg_comp, ticks = 3, seed = 22, what = "two_group compound per-group elig")
  run_in("rust", m_tg, go_tg_comp, ticks = 3, seed = 22)
  expect_identical(loop_stats()[["declined"]], 0L)

  go_tg_oneside <- abm_go(
    abm_match(pair = "opposite_group", sides = .group, .by = loc,
              eligible = .group == "alpha",
              abm_rules(hit ~ hit + 1L, when = !is.na(.partner)))
  )
  expect_engines_agree(m_tg, go_tg_oneside, ticks = 2, seed = 23, what = "two_group single-side false")

  go_tg_dbl <- abm_go(
    abm_match(pair = "opposite_group", sides = .group, .by = loc_d,
              abm_rules(hit ~ hit + 1L, when = !is.na(.partner)))
  )
  expect_engines_agree(m_tg, go_tg_dbl, ticks = 2, seed = 24, what = "two_group dbl key fallback")
  run_in("rust", m_tg, go_tg_dbl, ticks = 2, seed = 24)
  expect_identical(loop_stats()[["declined"]], 0L)

  # a bare logical eligibility column with NAs, on an identity-keyed larger side
  m_lgl <- abm_setup(
    agents = list(
      cells = abm_agents(n = 80, loc = ~seq_len(n),
                         grown = ~sample(c(TRUE, FALSE, NA), n, TRUE)),
      eaters = abm_agents(n = 25, loc = ~sample(1:90, n, TRUE), energy = 0)
    ),
    seed = 45
  )
  go_tg_lgl <- abm_go(
    abm_match(pair = "opposite_group", sides = .group, .by = loc,
              eligible = .group == "eaters" | (.group == "cells" & grown),
              abm_rules(energy ~ energy + 1, when = .group == "eaters" & !is.na(.partner)),
              abm_rules(grown ~ FALSE, when = .group == "cells" & !is.na(.partner)))
  )
  expect_engines_agree(m_lgl, go_tg_lgl, ticks = 3, seed = 25, what = "two_group bare logical elig with NA")
  run_in("rust", m_lgl, go_tg_lgl, ticks = 3, seed = 25)
  expect_identical(loop_stats()[["declined"]], 0L)

  # 4. GridCsr cell_vals: multiple agents/cell, NAs, cand_mask, and dist_strict = TRUE
  m_csr <- abm_setup(
    agents = abm_agents(
      n = 90,
      grp = ~c(NA_integer_, sample(1:3, n - 1L, TRUE)),
      active = ~runif(n) > 0.25,
      same_frac = 0,
      diff_cnt = 0L
    ),
    space = abm_space("grid", dims = c(6, 6), torus = TRUE),
    seed = 44
  )
  go_csr_na <- abm_go(
    abm_neighbours(same_frac ~ mean(grp == own_grp), within = .dist <= 2)
  )
  expect_engines_agree(m_csr, go_csr_na, ticks = 3, seed = 31, what = "GridCsr cell_vals with NAs")
  run_in("rust", m_csr, go_csr_na, ticks = 3, seed = 31)
  expect_identical(loop_stats()[["declined"]], 0L)

  m_csr2 <- abm_setup(
    agents = abm_agents(
      n = 90,
      grp = ~sample(1:3, n, TRUE),
      active = ~runif(n) > 0.3,
      same_frac = 0,
      diff_cnt = 0L
    ),
    space = abm_space("grid", dims = c(6, 6), torus = FALSE),
    seed = 45
  )
  go_csr_mask <- abm_go(
    abm_neighbours(same_frac ~ mean(grp == own_grp), within = .dist <= 2 & active)
  )
  expect_engines_agree(m_csr2, go_csr_mask, ticks = 3, seed = 32, what = "GridCsr cell_vals with cand_mask")
  run_in("rust", m_csr2, go_csr_mask, ticks = 3, seed = 32)
  expect_identical(loop_stats()[["declined"]], 0L)

  go_csr_strict <- abm_go(
    abm_neighbours(diff_cnt ~ sum(grp != own_grp), within = .dist < 0.5)
  )
  expect_engines_agree(m_csr2, go_csr_strict, ticks = 3, seed = 33, what = "GridCsr cell_vals strict r < 0.5 multi-per-cell")
  run_in("rust", m_csr2, go_csr_strict, ticks = 3, seed = 33)
  expect_identical(loop_stats()[["declined"]], 0L)
})

test_that("grouped rules under a match: draw-only rules take the whole-vector path, others the per-group one", {
  tm <- function(n, ...) abm_setup(agents = abm_agents(n = n, ...), globals = list(p = 0.4), seed = 7)
  native <- function(m, go, ticks = 5, seed = 11, what) {
    expect_engines_agree(m, go, ticks = ticks, seed = seed, what = what)
    run_in("rust", m, go, ticks = ticks, seed = seed)
  }

  # 1. the SIR shape: character state, a global, partner columns, and a recovery rule
  m_sir <- tm(60, state = ~if_else(seq_len(n) <= 10, "I", "S"), sick_for = 0,
              recover_after = ~pmax(1, rnorm(n, 2, 0.5)))
  go_sir <- abm_go(
    abm_match(pair = "one_of"),
    abm_rules(state ~ if_else(state == "S" & partner_state == "I" & runif(n()) < p, "I", state)),
    abm_rules(sick_for ~ sick_for + 1, when = state == "I"),
    abm_rules(state ~ if_else(state == "I" & sick_for > recover_after & runif(n()) < 0.5, "R", state))
  )
  native(m_sir, go_sir, what = "SIR shape under one_of")
  expect_identical(loop_stats()[["declined"]], 0L)

  # 2. two draw sites, groups of two and an odd population (one NA group)
  go_two <- abm_go(
    abm_match(pair = "random"),
    abm_rules(x ~ if_else(runif(n()) < 0.5 & runif(n()) < 0.7, x + 1, x - 1))
  )
  native(tm(41, x = 0), go_two, what = "two draw sites, odd population")
  expect_identical(loop_stats()[["declined"]], 0L)

  # 3. narrowed by `when` under a match
  go_when <- abm_go(
    abm_match(pair = "random"),
    abm_rules(x ~ x + runif(n()), when = x > 0)
  )
  native(tm(40, x = ~runif(n) - 0.3), go_when, what = "when under a match")
  expect_identical(loop_stats()[["declined"]], 0L)

  # 3b. `runif(1)`: one draw per group, so the whole-vector path only where every
  # group is one agent (a network match), not for pairs or a group of unmatched
  go_one <- function(pair) {
    abm_go(abm_match(pair = pair),
           abm_rules(x ~ if_else(!is.na(.partner) & runif(1) < 0.5 & x > runif(1) - 1,
                                 partner_x, x + 1)))
  }
  ring <- abm_setup(agents = abm_agents(n = 80, x = ~runif(n)),
                    network = abm_network(type = "ring", degree = 2), seed = 7)
  sparse <- abm_setup(agents = abm_agents(n = 80, x = ~runif(n)),
                      network = abm_network(type = "poisson", degree = 1), seed = 7)
  native(ring, go_one("network"), what = "runif(1), one-agent groups")
  expect_identical(loop_stats()[["declined"]], 0L)
  native(sparse, go_one("network"), what = "runif(1), some agents unmatched")
  native(tm(41, x = ~runif(n)), go_one("random"), what = "runif(1) per pair")

  # 4. not eligible for the whole-vector path: per-group evaluation, one RNG load
  go_norm <- abm_go(abm_match(pair = "random"), abm_rules(x ~ x + rnorm(n())))
  native(tm(41, x = 0), go_norm, what = "rnorm per group")
  go_mean <- abm_go(abm_match(pair = "random"), abm_rules(x ~ x - mean(x)))
  native(tm(41, x = ~runif(n)), go_mean, what = "mean per group")

  # 5. case_when with a draw in a value and in the default, every agent its own group
  go_cw <- abm_go(
    abm_match(pair = "one_of"),
    abm_rules(x ~ case_when(x > 0.5 ~ runif(n()), .default = x + runif(n())))
  )
  native(tm(40, x = ~runif(n)), go_cw, what = "case_when draws under one_of")
  expect_identical(loop_stats()[["declined"]], 0L)
})

test_that("in-place writes: character columns, and across nested-step blocks", {
  # the setup must come back untouched whatever the loop wrote in place
  untouched <- function(m, go, what) {
    before <- unserialize(serialize(m$groups, NULL))
    expect_engines_agree(m, go, ticks = 6, seed = 21, what = what)
    run_in("rust", m, go, ticks = 6, seed = 21)
    expect_identical(loop_stats()[["declined"]], 0L)
    expect_identical(m$groups, before, label = paste(what, ": setup agents after the runs"))
  }

  # a character column rewritten in full and under `when`, every tick
  m_chr <- abm_setup(
    agents = abm_agents(n = 50, state = ~sample(c("S", "I", "R"), n, TRUE), x = ~runif(n)),
    seed = 3
  )
  go_chr <- abm_go(
    abm_rules(state ~ if_else(x < 0.3, "I", state)),
    abm_rules(state ~ "R", when = state == "I" & x > 0.2),
    abm_rules(x ~ runif(n()))
  )
  untouched(m_chr, go_chr, "character column in place")

  # rules after a nested match block, then deaths and births: the block markers
  # keep the loop's own vectors writable in place
  m_blk <- abm_setup(
    agents = list(
      a = abm_agents(n = 30, loc = ~sample(1:10, n, TRUE), e = ~runif(n), tag = "a"),
      b = abm_agents(n = 20, loc = ~sample(1:10, n, TRUE), e = ~runif(n), tag = "b")
    ),
    seed = 5
  )
  go_blk <- abm_go(
    abm_match(pair = "opposite_group", sides = .group, .by = loc,
              abm_rules(e ~ e + 1, when = .group == "a" & !is.na(.partner)),
              abm_rules(tag ~ "fed", when = .group == "b" & !is.na(.partner))),
    abm_rules(e ~ e - 0.4, tag ~ if_else(e < 0.5, "low", tag)),
    abm_rules(loc ~ sample(1:10, n(), TRUE)),
    abm_death(when = e < 0),
    abm_birth(when = .group == "a" & runif(n()) < 0.1, cost = e ~ e / 2)
  )
  untouched(m_blk, go_blk, "writes after a nested match block")
})

test_that("nearest match with cost = reading relation columns runs natively and agrees with R", {
  # Directed preferences on a bipartite population: forward rank, backward rank,
  # presence (.pref / .pref_back), and missing pairs (NA)
  edges <- data.frame(
    from = c(1L, 1L, 2L, 2L, 3L, 4L, 5L, 6L),
    to   = c(4L, 5L, 5L, 6L, 6L, 1L, 2L, 1L),
    r    = c(2,  1,  1,  3,  2,  5,  1,  4),
    prio = c(10L, 20L, 5L, 15L, 1L, 3L, 2L, 8L),
    ok   = c(TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE, TRUE),
    tag  = c("a", "b", "a", "b", "a", "b", "a", "b")
  )
  m <- abm_setup(
    agents = list(
      men   = abm_agents(n = 3, worst = 0, pick = NA_integer_, cval = NA_real_),
      women = abm_agents(n = 3, tag = "b")
    ),
    relations = list(pref = abm_relation(edges, r = NA_real_, prio = NA_integer_,
                                         ok = NA, tag = NA_character_)),
    seed = 1
  )
  go_rel <- abm_go(
    abm_match(
      pair = "nearest",
      cost = if_else(.pref & pref_ok & pref_r > own_worst,
                     pref_r + if_else(.pref_back, 0.01 * pref_prio_back, 0) +
                       if_else(pref_tag == tag, 0, 0.5),
                     NA_real_),
      eligible = .group == "men", among = .group == "women",
      abm_rules(pick ~ .partner, cval ~ .cost, worst ~ if_else(!is.na(.partner), pref_r, worst))
    )
  )
  expect_engines_agree(m, go_rel, ticks = 3, seed = 7, what = "nearest cost= with relations")
  run_in("rust", m, go_rel, ticks = 3, seed = 7)
  expect_identical(loop_stats()[["declined"]], 0L)
})

test_that("blindspot fixes: .dx/.dy, nb_view expr & multi-group, one_of own_ among, .x/.y setup, birth(n=~), hybrid space, abm_repeat(~), matrix cols", {
  # 1. .dx/.dy signed torus displacements in abm_neighbours()
  m_dx <- abm_setup(
    agents  = abm_agents(n = 25L, mx = 0, my = 0),
    space   = abm_space(type = "continuous", dims = c(10, 10), torus = TRUE),
    globals = list(r = 3.0), seed = 1
  )
  go_dx <- abm_go(
    abm_neighbours(mx ~ mean(.dx), my ~ mean(.dy),
                   within = .id != own_.id & .dist <= r, .default = 0),
    abm_move(to = offset(0.1 * mx, 0.1 * my))
  )
  expect_engines_agree(m_dx, go_dx, ticks = 4, seed = 1, what = ".dx/.dy torus")
  run_in("rust", m_dx, go_dx, ticks = 4, seed = 1)
  expect_identical(loop_stats()[["declined"]], 0L)

  # 2a. col[which.max(other)] in abm_neighbours() on grid
  m_am <- abm_setup(
    agents = abm_agents(coop = ~runif(n) < 0.5, pay = ~runif(n), best = FALSE),
    space  = abm_space(type = "grid", dims = c(6, 6), diagonals = TRUE, torus = TRUE),
    seed = 2
  )
  go_am <- abm_go(
    abm_neighbours(best ~ coop[which.max(pay)]),
    abm_rules(coop ~ best)
  )
  expect_engines_agree(m_am, go_am, ticks = 4, seed = 2, what = "neighbours argmax")
  run_in("rust", m_am, go_am, ticks = 4, seed = 2)
  expect_identical(loop_stats()[["declined"]], 0L)

  # 2b. multi-group on="patches" abm_neighbours()
  m_mg <- abm_setup(
    agents = list(patches = abm_agents(v = ~runif(n), vb = 0), bugs = abm_agents(n = 5L)),
    space  = abm_space(type = "grid", dims = c(5, 5), on = "patches"),
    seed = 3
  )
  go_mg <- abm_go(abm_neighbours(vb ~ mean(v), .default = 0))
  expect_engines_agree(m_mg, go_mg, ticks = 3, seed = 3, what = "multi-group patch neighbours")
  run_in("rust", m_mg, go_mg, ticks = 3, seed = 3)
  expect_identical(loop_stats()[["declined"]], 0L)

  # 2c. pair = "one_of" with own_<col> in among =
  m_oo <- abm_setup(
    agents  = abm_agents(n = 20L, op = ~sample.int(3L, n, replace = TRUE), pick = NA_integer_),
    network = abm_network(type = "empty"), seed = 4
  )
  go_oo <- abm_go(
    abm_match(pair = "one_of", among = op == own_op & .id != own_.id,
              abm_rules(pick ~ .partner))
  )
  expect_engines_agree(m_oo, go_oo, ticks = 3, seed = 4, what = "one_of own_ among")
  run_in("rust", m_oo, go_oo, ticks = 3, seed = 4)
  expect_identical(loop_stats()[["declined"]], 0L)

  # 3. .x/.y in abm_agents() on continuous space
  m_xy <- abm_setup(
    agents = abm_agents(n = 15L, side = ~if_else(.x < 5, "L", "R")),
    space  = abm_space(type = "continuous", dims = c(10, 10)), seed = 5
  )
  expect_identical(m_xy$groups$agents$side == "L", m_xy$groups$agents$.x < 5)

  # 4. empty-group schema spawning + formula abm_birth(n = ~rate)
  m_b <- abm_setup(agents = abm_agents(n = 0L, x = ~rnorm(n)), globals = list(rate = 3L))
  go_b <- abm_go(abm_birth(n = ~rate))
  expect_engines_agree(m_b, go_b, ticks = 3, seed = 6, what = "empty-group formula birth")

  # 5. hybrid continuous-on-grid space
  m_hyb <- abm_setup(
    agents = list(patches = abm_agents(p = 0, pb = 0),
                  turtles = abm_agents(n = 10L, th = ~runif(n, -pi, pi), s = 0)),
    space  = abm_space(type = "continuous", dims = c(10, 10), patches = c(5, 5),
                       on = "patches", diagonals = FALSE, torus = TRUE),
    seed = 7
  )
  go_hyb <- abm_go(
    abm_tell(p ~ 1, to = .cell, .resolve = "add", when = .group == "turtles"),
    abm_neighbours(pb ~ mean(p), .default = 0),
    abm_rules(s ~ cell_p, when = .group == "turtles"),
    abm_move(to = offset(0.5 * cos(th), 0.5 * sin(th)), who = "turtles")
  )
  expect_engines_agree(m_hyb, go_hyb, ticks = 4, seed = 7, what = "hybrid continuous-on-grid")

  # 6. abm_repeat() with formula until = ~...
  m_rep <- abm_setup(agents = abm_agents(n = 10L, x = 0L))
  go_rep <- abm_go(abm_repeat(abm_rules(x ~ x + 1L), until = ~all(x >= 3L), max = 10L))
  expect_engines_agree(m_rep, go_rep, ticks = 1, seed = 8, what = "abm_repeat formula until")
  r_rep <- run_in("rust", m_rep, go_rep, ticks = 1, seed = 8)
  expect_identical(loop_stats()[["declined"]], 0L)
  expect_true(all(r_rep$agents$x[r_rep$agents$tick == 1L] == 3L))

  # 7. fixed-width matrix columns
  m_mat <- abm_setup(
    agents  = abm_agents(n = 12L, w = ~matrix(runif(n * 3), n, 3), s = 0),
    globals = list(v = c(1, 2, 3)), seed = 9
  )
  go_mat <- abm_go(
    abm_rules(s ~ as.double(w %*% v)),
    abm_rules(w ~ w + 0.1, when = s > 2)
  )
  expect_engines_agree(m_mat, go_mat, ticks = 3, seed = 9, what = "matrix columns")
})

test_that("one_of among the same value finds partners once births leave the ids unsorted", {
  # births in the first group: its new ids stand before the second group's
  m <- abm_setup(agents = list(a = abm_agents(n = 6, k = ~rep(1:2, 3)),
                               b = abm_agents(n = 4, k = ~rep(1:2, 2))), seed = 1)
  go <- abm_go(abm_birth(when = .group == "a" & runif(n()) < .5),
               abm_match(pair = "one_of", among = k == own_k & .id != own_.id),
               abm_rules(p ~ partner_k, alone ~ is.na(.partner)))
  expect_engines_agree(m, go, ticks = 3, seed = 2, what = "one_of same value after births")
})

test_that("the globals log of natively closed ticks is global_table()'s", {
  f <- function(x) x
  rows <- list(list(s = 1, v = 1:3, m = diag(2), l = list(1:2), e = NULL, f = f),
               list(s = 2, v = 4L, m = diag(2), l = list("a"), e = NULL, f = f))
  fast <- function(rows) rl_globals_fast(rows, list(NULL, NULL), rows[[1]])
  slow <- function(rows) global_table(lapply(seq_along(rows), function(t) global_cells(list(globals = rows[[t]]), t - 1L)))
  for (k in c("s", "m", "l", "e")) {
    r <- lapply(rows, `[`, k)
    expect_identical(fast(r), slow(r), info = k)
  }
  # a vector that is one value at some tick, a function: left to global_table()
  expect_null(fast(lapply(rows, `[`, "v")))
  expect_null(fast(lapply(rows, `[`, "f")))
  # no globals at all
  none <- list(list(), list())
  expect_identical(fast(none), slow(none))
})

test_that("a kept loop recompiles its measures and until when they change", {
  m <- abm_setup(agents = abm_agents(n = 20, x = ~runif(n)), seed = 1)
  go <- abm_go(abm_rules(x ~ x + runif(n())))
  run <- function(ms, until = NULL) {
    args <- list(m, go, ticks = 6, seed = 3, measures = ms, record = "globals", progress = FALSE)
    if (!is.null(until)) args$until <- until
    do.call(abm_run, args)$model
  }
  a <- run(list(z = ~sum(x)))
  b <- run(list(z = ~max(x)))
  expect_identical(a, run(list(z = ~sum(x))))
  expect_false(identical(a$z, b$z))
  expect_lt(nrow(run(list(z = ~sum(x)), ~mean(x) > 1.5)), nrow(a))
  expect_identical(nrow(run(list(z = ~sum(x)), ~mean(x) > 99)), nrow(a))
})

test_that("a seeded run does not depend on the runs before it or on its measures", {
  # a conditional update with a gated `runif()` draws for the rows its gate lets
  # through: that choice once hung on whether the column was private at that moment
  withr::local_options(tidyABM.engine = "rust", tidyABM.rng = "fast")
  m <- abm_setup(agents = abm_agents(n = 400, s = ~if_else(seq_len(n) <= 40, "I", "S"), z = 0),
                 seed = 1)
  rule <- abm_rules(z ~ if_else(s == "I" & runif(n()) < .3, z + 1, z))
  gos <- list(plain = abm_go(rule),
              # the first step makes the column private, compiling the second undoes it
              after = abm_go(abm_rules(z ~ z + 1), rule),
              pairs = abm_go(abm_match(pair = "one_of", abm_rules(
                z ~ if_else(partner_s == "I" & runif(n()) < .3, z + 1, z)))))
  for (k in names(gos)) {
    run <- function(ms) abm_run(m, gos[[k]], ticks = 8, seed = 1, measures = ms, progress = FALSE)
    ms <- list(a = ~sum(z))
    cold <- run(ms)
    expect_identical(run(ms)$agents, cold$agents, info = k)
    expect_identical(run(list(a = ~sum(z), b = ~max(z)))$agents, cold$agents, info = k)
  }
})

test_that("multi-group window narrowing agrees with R on NAs, empty groups, missing cols, mixed types", {
  m <- abm_setup(
    agents = list(
      firms = abm_agents(n = 12, x = ~c(1:10, NA, 12), k = ~seq_len(n), only_f = ~seq_len(n) * 2),
      households = abm_agents(n = 30, x = ~seq_len(n) / 2, k = ~seq_len(n) * 1.5),
      empty = abm_agents(n = 0, x = numeric())
    ),
    globals = list(s_all = 0, s_f = 0, mx = 0, mn = 0, any_hi = FALSE)
  )
  go <- abm_go(
    abm_global(
      s_all ~ sum(x, na.rm = TRUE),
      s_f ~ sum(only_f, na.rm = TRUE),
      mx ~ max(k, na.rm = TRUE),
      mn ~ min(only_f, na.rm = TRUE),
      any_hi ~ any(only_f > 10, na.rm = TRUE)
    ),
    abm_rules(x ~ x + 0.1, when = .group == "firms")
  )
  expect_engines_agree(m, go, ticks = 3, seed = 7)
})

test_that("single-pass per-group (.by) rules agree with R on singletons, NAs, when, and draws", {
  m <- abm_setup(
    agents = abm_agents(
      n = 40,
      grp = ~c(1L, rep(2:9, length.out = n - 1L)),
      x = ~ifelse(seq_len(n) %% 7 == 0, NA_real_, seq_len(n) / 3),
      y = 0,
      z = 0
    )
  )
  go <- abm_go(
    abm_rules(
      y ~ sum(x, na.rm = TRUE) / n(),
      z ~ x - mean(x, na.rm = TRUE) + runif(1),
      .by = grp
    ),
    abm_rules(
      y ~ max(y, na.rm = TRUE) + runif(n()),
      .by = grp,
      when = !is.na(x)
    )
  )
  expect_engines_agree(m, go, ticks = 4, seed = 19)
})

test_that("Tahap 4: nearest, weighted one_of (including tied weights under fast), and radius neighbours", {
  # 1-D and 2-D nearest match agree with R
  m1 <- abm_setup(
    agents = abm_agents(n = 30, val = ~seq_len(n) / 3, got = 0),
    space = abm_space("continuous", dims = 10, torus = TRUE),
    seed = 5
  )
  go_near <- abm_go(abm_match(pair = "nearest", abm_rules(got ~ partner_val)))
  expect_engines_agree(m1, go_near, ticks = 2, seed = 5)

  m2 <- abm_setup(
    agents = abm_agents(n = 30, val = ~seq_len(n) / 3, got = 0),
    space = abm_space("continuous", dims = c(10, 10), torus = FALSE),
    seed = 6
  )
  expect_engines_agree(m2, go_near, ticks = 2, seed = 6)

  # Tied weights in one_of run natively (0 declines) under fast RNG
  withr::local_options(tidyABM.engine = "rust", tidyABM.rng = "fast")
  mw <- abm_setup(agents = abm_agents(n = 40, w = ~rep(c(1, 2, 3, 4), 10), got = 0L), seed = 1)
  go_w <- abm_go(abm_match(pair = "one_of", weight = w, abm_rules(got ~ partner_.id)))
  rw <- abm_run(mw, go_w, ticks = 3, seed = 1, progress = FALSE)
  expect_equal(loop_stats()[["declined"]], 0)
  expect_true(all(rw$agents$got != rw$agents$.id))

  # Radius neighbours: n = 0, 1, 2, torus/non-torus, radius > dim
  for (tor in c(TRUE, FALSE)) {
    for (n_ag in c(0L, 1L, 2L, 25L)) {
      ms <- abm_setup(
        agents = abm_agents(n = n_ag, v = ~seq_len(n) * 1.0, avg = 0, mdx = 0),
        space = abm_space("continuous", dims = c(5, 5), torus = tor),
        seed = 3
      )
      go_r <- abm_go(
        abm_neighbours(within = .dist <= 8, avg ~ mean(v), mdx ~ mean(.dx), .default = 0)
      )
      expect_engines_agree(ms, go_r, ticks = 2, seed = 3)
    }
  }
})

test_that("one_of with among = .dist <= r uses spatial buckets and agrees with R", {
  for (tor in c(TRUE, FALSE)) {
    # 2-D pure .dist <= r and .dist < r & extra condition
    m2 <- abm_setup(
      agents = abm_agents(n = 80, kind = ~rep(c(1L, 2L), 40), got = 0L),
      space = abm_space("continuous", dims = c(20, 20), torus = tor),
      globals = list(r = 3.5),
      seed = 4
    )
    go_pure <- abm_go(abm_match(pair = "one_of", among = .dist <= r, abm_rules(got ~ .partner)))
    go_conj <- abm_go(abm_match(pair = "one_of", among = .dist < r & kind == own_kind,
                                abm_rules(got ~ .partner)))
    expect_engines_agree(m2, go_pure, ticks = 2, seed = 4)
    expect_engines_agree(m2, go_conj, ticks = 2, seed = 4)
    # 1-D
    m1 <- abm_setup(
      agents = abm_agents(n = 60, got = 0L),
      space = abm_space("continuous", dims = 20, torus = tor),
      globals = list(r = 2.5),
      seed = 5
    )
    expect_engines_agree(m1, go_pure, ticks = 2, seed = 5)
  }
})

test_that("abm_neighbours 1-D band abs(col - own_col) < c / <= c uses Band1D and agrees with R", {
  # Non-spatial bounded confidence (n > 64 triggers Band1D)
  m_bc <- abm_setup(
    agents = abm_agents(n = 120, op = ~runif(n), new_op = 0, cnt = 0L),
    globals = list(eps = 0.15),
    seed = 7
  )
  go_bc <- abm_go(
    abm_neighbours(within = abs(op - own_op) <= eps, new_op ~ mean(op), cnt ~ n(), .default = 0)
  )
  expect_engines_agree(m_bc, go_bc, ticks = 2, seed = 7)

  # Spatial band abs(.y - own_.y) < c with .dx (like Helbing pedestrians)
  m_sp <- abm_setup(
    agents = abm_agents(n = 120, vx = ~runif(n), avg_dx = 0),
    space = abm_space("continuous", dims = c(20, 10), torus = c(TRUE, FALSE)),
    globals = list(band = 1.2),
    seed = 8
  )
  go_sp <- abm_go(
    abm_neighbours(within = abs(.y - own_.y) < band & .id != own_.id,
                   avg_dx ~ mean(.dx * vx), .default = 0)
  )
  expect_engines_agree(m_sp, go_sp, ticks = 2, seed = 8)
})

test_that("multi-group exec_by and checks/until narrow to relevant groups", {
  m <- abm_setup(
    agents = list(
      firms = abm_agents(n = 15, sector = ~rep(1:3, 5), rev = ~seq_len(n) * 1.0, share = 0),
      households = abm_agents(n = 200, cash = ~seq_len(n) * 0.5)
    )
  )
  go <- abm_go(
    abm_rules(share ~ rev / sum(rev), .by = sector),
    abm_rules(rev ~ rev + 1, when = .group == "firms")
  )
  expect_engines_agree(m, go, ticks = 3, seed = 11,
                       checks = list(ok = ~sum(rev, na.rm = TRUE) > 0),
                       until = ~sum(rev, na.rm = TRUE) > 500)
})

test_that("abm_match(random/one_of, .by = ) runs natively in Rust and agrees with R", {
  m <- abm_setup(
    agents = abm_agents(
      n = 80,
      grp = ~c(NA_integer_, rep(1:10, length.out = n - 1L)),
      ok = ~seq_len(n) %% 5 != 0,
      cand = ~seq_len(n) %% 3 != 0,
      got = 0L
    ),
    seed = 9
  )
  go_rand <- abm_go(abm_match(pair = "random", .by = grp, eligible = ok, abm_rules(got ~ .partner)))
  go_one  <- abm_go(abm_match(pair = "one_of", .by = grp, eligible = ok, among = cand, abm_rules(got ~ .partner)))
  expect_engines_agree(m, go_rand, ticks = 3, seed = 9)
  expect_engines_agree(m, go_one, ticks = 3, seed = 9)
})

test_that("SnapCols, mixed GlobalCols, multi-group windowing, and fused grid/gated kernels match R", {
  # 1. SnapCols: new col on tick 1, LGL->INT->DBL widening, character mutations, births/deaths, and spill()
  m_snap <- abm_setup(
    agents = list(
      firm = abm_agents(n = 8, cpe = ~c(1:6, NA, 8) * 1.0, lossg = ~seq_len(n) * 2.0,
                        seize = ~seq_len(n) * 0.5, sales = 0, w = TRUE, tag = "init"),
      hh   = abm_agents(n = 30, firm = ~rep(1:8, length.out = n), spend = ~seq_len(n) * 0.25,
                        inc = 0, tag = "hh")
    ),
    globals = list(n_cpe = 0L, net_loss = 0, label = "t0", box = list(numeric()), vec = c(1, 2)),
    seed = 12
  )
  go_snap <- abm_go(
    abm_global(
      n_cpe    ~ sum(!is.na(cpe)),
      net_loss ~ sum(lossg[.group == "firm"] - seize[.group == "firm"]),
      label    ~ if (.tick %% 2L == 0L) "even" else "odd"
    ),
    abm_rules(inc ~ if_else(.group == "hh", sum(cpe[.group == "firm"], na.rm = TRUE), 0), .by = firm),
    abm_match(pair = "one_of", eligible = .group == "hh", among = .group == "firm"),
    abm_tell(sales ~ spend, to = .partner, when = .group == "hh", .resolve = "sum"),
    abm_rules(
      fresh ~ .tick * 2L,
      w     ~ if (.tick == 1L) 3L else if (.tick >= 2L) 3.5 else w,
      tag   ~ paste0("t", .tick),
      when  = .group == "firm"
    ),
    abm_birth(when = .group == "hh" & .id <= 10L & .tick == 2L),
    abm_death(when = .group == "hh" & .id == 9L & .tick == 3L)
  )
  expect_engines_agree(m_snap, go_snap, ticks = 4, seed = 17, what = "SnapCols + mixed GlobalCols + Gross kernels")

  # Mid-run new list-column forces SnapCols::spill() after tick 2
  go_spill <- abm_go(
    abm_rules(sales ~ sales + 1, when = .group == "firm"),
    abm_rules(bag ~ as.list(seq_len(n())), when = .group == "firm" & .tick >= 3L)
  )
  expect_engines_agree(m_snap, go_spill, ticks = 4, seed = 18, what = "SnapCols mid-run list-column spill")

  # 2. Fused grid any(col == k) + 2-branch case_when (Fire shape) and gated Ising block
  m_fire <- abm_setup(
    agents = abm_grid(dims = c(6, 6), state = ~sample(1:3, n, TRUE)),
    seed = 21
  )
  go_fire <- abm_go(
    abm_neighbours(hot ~ any(state == 2L)),
    abm_rules(state ~ case_when(state == 2L ~ 3L, state == 1L & hot ~ 2L, TRUE ~ state))
  )
  expect_engines_agree(m_fire, go_fire, ticks = 4, seed = 22, what = "fused grid any(state == 2L) + case_when")
})

test_that("go blocks whose neighbour rules differ in target or function only are not mixed up", {
  m <- abm_setup(agents = abm_agents(n = 63, x = ~runif(n), y = ~runif(n)),
                 network = abm_network(type = "grid", dims = c(9, 7), torus = TRUE), seed = 5)
  gos <- list(abm_go(abm_neighbours(x ~ mean(y))), abm_go(abm_neighbours(x ~ sum(y))),
              abm_go(abm_neighbours(u ~ sum(y))))
  run <- function(engine) withr::with_options(list(tidyABM.engine = engine), lapply(gos, function(go) {
    abm_run(m, go, ticks = 1, seed = 1)$agents
  }))
  expect_equal(run("auto"), run("r"))
})

test_that("case_when scoped blocks, vector rdist, MeasureCols, and grid own-cmp stencils match R", {
  # 1. Scoped `{ u <- ... }` inside case_when (sp-27 Bilingual AB shape + outer-local shadowing)
  # and 2-D grid `mean(col == k)` + `mean(col != own_col)` / `sum(col == own_col)` across torus & non-torus
  for (torus in c(TRUE, FALSE)) {
    for (diag in c(FALSE, TRUE)) {
      m_ab <- abm_setup(
        agents = abm_agents(lang = ~sample(c("A", "B", "AB"), n, replace = TRUE),
                            k = ~sample(1:3, n, replace = TRUE),
                            v = ~sample(c(0.5, 1.5, 2.5), n, replace = TRUE),
                            a = 0, b = 0, border = 0, same_k = 0L, any_v = FALSE, all_k = FALSE),
        space  = abm_space(type = "grid", dims = c(7, 6), torus = torus, diagonals = diag),
        seed   = 31
      )
      go_ab <- abm_go(
        abm_neighbours(a ~ mean(lang == "A"), b ~ mean(lang == "B")),
        abm_rules(
          lang ~ {
            u <- rep(0.25, n())
            out <- case_when(
              lang == "A"  & runif(n()) < b / 2 ~ "AB",
              lang == "B"  & runif(n()) < a / 2 ~ "AB",
              lang == "AB" ~ {
                u <- runif(n())
                if_else(u < (1 - a) / 2, "B", if_else(u > 1 - (1 - b) / 2, "A", "AB"))
              },
              .default = lang
            )
            if_else(u == 0.25, out, "ERR")
          },
          k ~ if_else(runif(n()) < 0.3, sample(1:3, n(), replace = TRUE), k)
        ),
        abm_neighbours(
          border ~ mean(lang != own_lang),
          same_k ~ sum(k == own_k),
          any_v  ~ any(v == own_v),
          all_k  ~ all(k != own_k)
        )
      )
      expect_engines_agree(
        m_ab, go_ab, ticks = 4, seed = 33, record = "globals",
        measures = list(m_border = ~mean(border), m_bi = ~mean(lang == "AB"), tag = ~if (.tick %% 2L == 0L) "e" else "o"),
        checks   = list(ok = ~all(border >= 0 & border <= 1)),
        what     = sprintf("sp-27 grid own-cmp torus=%s diag=%s", torus, diag)
      )
    }
  }

  # 2. Vector-recycled rbinom / rpois / rexp / rlnorm (ns-82 Epistemic Networks shape) + native `until`
  m_ep <- abm_setup(
    agents  = abm_agents(n = 9L, a = ~runif(n, 0, 4), b = ~runif(n, 0, 4),
                         tries = 0, wins = 0L, pts = 0L, wait = 0, lnv = 0),
    network = abm_network(type = "ring", degree = 2),
    globals = list(edge = 0.001, trials = 50),
    seed    = 41
  )
  go_ep <- abm_go(
    abm_rules(tries ~ if_else(a / (a + b) > 0.5, trials, 0)),
    abm_rules(
      wins ~ rbinom(n(), tries, 0.5 + edge),
      pts  ~ rpois(n(), tries * 0.1),
      wait ~ rexp(n(), a + 0.5),
      lnv  ~ rlnorm(n(), a * 0.1, b * 0.1)
    ),
    abm_rules(a ~ a + wins, b ~ b + tries - wins)
  )
  expect_engines_agree(
    m_ep, go_ep, ticks = 6, seed = 42, record = "globals",
    measures = list(using = ~mean(a / (a + b) > 0.5), tot_w = ~sum(wins)),
    until    = ~!any(a / (a + b) > 0.5) | .tick >= 4L,
    what     = "ns-82 vector rdist + MeasureCols + native until"
  )

  # 3. MeasureCols mid-run type-change spill (integer on tick 0..1, double on tick 2+)
  go_mspill <- abm_go(abm_rules(tries ~ tries + 1))
  expect_engines_agree(
    m_ep, go_mspill, ticks = 4, seed = 43, record = "globals",
    measures = list(m = ~if (.tick < 2L) 1L else 1.5),
    what     = "MeasureCols type-widening spill"
  )

  # 4. a global that first appears during the run: the globals are rows, the measures columns
  expect_engines_agree(
    m_ep, abm_go(abm_global(late ~ sum(a)), abm_rules(a ~ a + 1)), ticks = 4, seed = 44,
    record = "globals", measures = list(m = ~mean(a), big = ~max(a) > 5),
    what = "MeasureCols with a late global"
  )
})
