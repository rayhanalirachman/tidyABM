# Migration phase 2: Rust draws through R's own generator (C API) give R's stream.
# Every comparison is identical() on the values and on `.Random.seed` afterwards.
# The rs_* entry points are called directly so that the Rust path, not the R
# fallback, is what is compared.

seeds <- c(1, 42, 2024, 777, 123456)

local_rng <- function(env = parent.frame()) {
  old <- RNGkind()
  withr::defer(suppressWarnings(RNGkind(old[[1]], old[[2]], old[[3]])), envir = env)
  withr::local_preserve_seed(.local_envir = env)
}

draw_cases <- function(n) { n <- as.integer(n); list(
  unif = list(function() rs_draw("unif", n, 0, 0), function() runif(n)),
  norm = list(function() rs_draw("norm", n, 0, 0), function() rnorm(n)),
  exp = list(function() rs_draw("exp", n, 0, 0), function() rexp(n)),
  index7 = list(function() rs_draw("index", n, 7, 0),
                function() as.double(sample.int(7, n, TRUE) - 1L)),
  index_max = list(function() rs_draw("index", n, as.double(.Machine$integer.max), 0),
                   function() as.double(sample.int(.Machine$integer.max, n, TRUE) - 1L)),
  runif = list(function() rs_draw("runif", n, -2, 3), function() runif(n, -2, 3)),
  runif_eq = list(function() rs_draw("runif", n, 1.5, 1.5), function() runif(n, 1.5, 1.5)),
  rnorm = list(function() rs_draw("rnorm", n, 2, 3), function() rnorm(n, 2, 3)),
  rnorm_sd0 = list(function() rs_draw("rnorm", n, 2, 0), function() rnorm(n, 2, 0)),
  rlnorm = list(function() rs_draw("rlnorm", n, 0.1, 0.5), function() rlnorm(n, 0.1, 0.5)),
  rexp = list(function() rs_draw("rexp", n, 2.5, 0), function() rexp(n, 2.5)),
  rpois = list(function() rs_draw("rpois", n, 3.5, 0), function() rpois(n, 3.5)),
  rpois_big = list(function() rs_draw("rpois", n, 50, 0), function() rpois(n, 50)),
  rbinom = list(function() rs_draw("rbinom", n, 10, 0.3), function() rbinom(n, 10, 0.3)),
  rbinom_big = list(function() rs_draw("rbinom", n, 1000, 0.3), function() rbinom(n, 1000, 0.3)))
}

test_that("draws through R's C API are R's draws, value and state", {
  local_rng()
  n <- big_n(1e6)
  for (seed in seeds) for (nm in names(cases <- draw_cases(n))) {
    expect_same_draws(cases[[nm]][[1]], cases[[nm]][[2]], seed, nm)
  }
  expect_identical(rs_draw("unif", 0L, 0, 0), double())
})

sample_cases <- function(n) list(
  perm_10 = c(10, 10, 0), part_1000 = c(1000, 300, 0), perm_big = c(n, n, 0),
  repl = c(1000, n, 1), one = c(1, 1, 0), one_repl = c(1, 5, 1),
  empty = c(0, 0, 0), none_repl = c(5, 0, 1),
  hash_1 = c(.Machine$integer.max, 1, 0), hash_150 = c(.Machine$integer.max, 150, 0),
  hash_big = c(.Machine$integer.max, min(n, 1e5), 0))

test_that("sample.int() from Rust matches R on every path", {
  local_rng()
  cases <- sample_cases(big_n(1e6))
  check <- function(a, seed, nm) {
    expect_same_draws(function() rs_sample_int(as.integer(a[1]), as.integer(a[2]), a[3] == 1),
                      function() sample.int(a[1], a[2], a[3] == 1), seed, nm)
  }
  for (seed in seeds) for (nm in names(cases)) check(cases[[nm]], seed, nm)
  if (identical(Sys.getenv("NOT_CRAN"), "true")) {
    # just above 1e7: hash version at size <= n / 2, selection above it
    check(c(1e7 + 1, 5e6, 0), 1, "hash edge")
    check(c(1e7 + 1, 5e6 + 1, 0), 1, "selection edge")
  }
})

test_that("the engine's sampling idioms are reproduced", {
  local_rng()
  x <- c("w", "x", "y", "z", "v")
  for (seed in seeds) {
    # shuffle() (utils.R), abm_sequential order, match candidate shuffles
    expect_same_draws(function() x[rs_sample_int(length(x), length(x), FALSE)],
                      function() shuffle(x), seed, "shuffle")
    # draw_from(): partner draws with replacement
    expect_same_draws(function() x[rs_sample_int(length(x), 12L, TRUE)],
                      function() draw_from(x, 12), seed, "draw_from")
    # single picks, move targets per mover, k neighbours without replacement
    expect_same_draws(function() rs_sample_int(17L, 1L, FALSE),
                      function() sample.int(17, 1L), seed, "pick one")
    expect_same_draws(function() rs_sample_int(8L, 40L, TRUE),
                      function() sample.int(8, 40, replace = TRUE), seed, "targets")
    expect_same_draws(function() rs_sample_int(9L, 4L, FALSE),
                      function() sample.int(9, 4), seed, "k neighbours")
    # run_seeds(): one seed per run
    expect_same_draws(function() rs_sample_int(.Machine$integer.max, 150L, FALSE),
                      function() sample.int(.Machine$integer.max, 150), seed, "run seeds")
    # coin flips
    expect_same_draws(function() rs_bernoulli(25L, 0.5),
                      function() stats::runif(25) < 0.5, seed, "coin flips")
  }
})

test_that("Bernoulli draws are runif(n) < p, NA probabilities included", {
  local_rng()
  p <- c(0, 1, 0.5, NA, NaN, -1, 2, 0.25)
  for (seed in seeds) {
    expect_same_draws(function() rs_bernoulli(1000L, 0.3),
                      function() runif(1000) < 0.3, seed, "scalar p")
    expect_same_draws(function() rs_bernoulli(length(p), p),
                      function() runif(length(p)) < p, seed, "vector p")
    expect_same_draws(function() rs_bernoulli(3L, NA_real_),
                      function() runif(3) < NA_real_, seed, "NA p")
  }
  expect_identical(rs_bernoulli(0L, 0.5), logical())
  expect_error(rust_call(rs_bernoulli(3L, c(0.1, 0.2))), class = "tidyABM_rust_error")
})

test_that("Rust draws follow every built-in RNG kind", {
  local_rng()
  n <- 2000L
  battery <- c(draw_cases(n)[c("unif", "norm", "exp", "rnorm", "runif", "rexp",
                               "rpois", "rbinom", "index7")],
    list(
      perm = list(function() rs_sample_int(300L, 300L, FALSE), function() sample.int(300)),
      repl = list(function() rs_sample_int(30L, n, TRUE), function() sample.int(30, n, TRUE)),
      hash = list(function() rs_sample_int(.Machine$integer.max, 50L, FALSE),
                  function() sample.int(.Machine$integer.max, 50)),
      bern = list(function() rs_bernoulli(n, 0.4), function() runif(n) < 0.4)))
  for (k in rust_rng_kinds$kind) for (nk in rust_rng_kinds$normal) {
    for (sk in rust_rng_kinds$sample) {
      suppressWarnings(RNGkind(k, nk, sk))
      expect_true(rust_rng_ok("rbinom"))
      for (nm in names(battery)) {
        expect_same_draws(battery[[nm]][[1]], battery[[nm]][[2]], 3,
                          paste(nm, "under", k, nk, sk))
      }
    }
  }
})

test_that("unverified RNG kinds make the Rust path decline", {
  def <- c("Mersenne-Twister", "Inversion", "Rejection")
  expect_true(rust_rng_ok(k = def))
  expect_false(rust_rng_ok(k = c("user-supplied", def[2:3])))
  expect_false(rust_rng_ok(k = c(def[1], "user-supplied", def[3])))
  expect_false(rust_rng_ok(k = c("A-Future-Kind", def[2:3])))
  # R-devel's 4th element is the binomial kind: only rbinom depends on it
  expect_true(rust_rng_ok("rbinom", k = c(def, "BTPE")))
  expect_false(rust_rng_ok("rbinom", k = c(def, "Another")))
  expect_true(rust_rng_ok("unif", k = c(def, "Another")))
})

test_that("declined draws are R's own, warnings included", {
  local_rng()
  local_mocked_bindings(rust_rng_ok = function(...) FALSE)
  for (seed in seeds[1:2]) {
    expect_same_draws(function() rust_draw("norm", 50), function() rnorm(50), seed, "norm")
    expect_same_draws(function() rust_draw("rbinom", 50, 5, 0.2),
                      function() rbinom(50, 5, 0.2), seed, "rbinom")
    expect_same_draws(function() rust_sample_int(20, 5), function() sample.int(20, 5),
                      seed, "sample.int")
    expect_same_draws(function() rust_bernoulli(9, 0.5), function() runif(9) < 0.5,
                      seed, "bernoulli")
  }
  local_mocked_bindings(rust_rng_ok = function(...) TRUE)
  # parameters for which R warns or gives NaN: Rust declines, R draws and warns
  bad <- list(list("runif", 2, 1), list("runif", NaN, 1), list("rnorm", 0, -1),
              list("rnorm", Inf, 1), list("rlnorm", 0, -1), list("rexp", -1, 0), list("rexp", 1e-320, 0),
              list("rpois", -1, 0), list("rbinom", 2.5, 0.5), list("rbinom", 5, 1.5))
  r_fun <- list(runif = runif, rnorm = rnorm, rlnorm = rlnorm, rexp = function(n, a, b) rexp(n, a),
                rpois = function(n, a, b) rpois(n, a), rbinom = rbinom)
  for (b in bad) {
    expect_null(rs_draw(b[[1]], 3L, b[[2]], b[[3]]))
    set.seed(1)
    w1 <- tryCatch(rust_draw(b[[1]], 3, b[[2]], b[[3]]), warning = conditionMessage)
    set.seed(1)
    w2 <- tryCatch(r_fun[[b[[1]]]](3, b[[2]], b[[3]]), warning = conditionMessage)
    expect_identical(w1, w2)
  }
  expect_identical(rust_draw("rpois", 0, 1), integer())
  expect_error(rust_call(rs_draw("rgamma", 1L, 1, 1)), class = "tidyABM_rust_error")
  expect_error(rust_call(rs_draw("unif", -1L, 0, 0)), class = "tidyABM_rust_error")
})

test_that("Rust and R draws interleave into one stream", {
  local_rng()
  for (nk in c("Inversion", "Box-Muller")) {
    suppressWarnings(RNGkind("Mersenne-Twister", nk, "Rejection"))
    for (seed in seeds) {
      expect_same_draws(
        function() list(runif(3), rs_draw("norm", 5L, 0, 0), rnorm(3),
                        rs_sample_int(10L, 4L, FALSE), sample(5),
                        rs_draw("unif", 1L, 0, 0), rnorm(1), rs_bernoulli(4L, 0.5),
                        rs_draw("norm", 1L, 0, 0), rexp(2)),
        function() list(runif(3), rnorm(5), rnorm(3), sample.int(10, 4), sample(5),
                        runif(1), rnorm(1), runif(4) < 0.5, rnorm(1), rexp(2)),
        seed, paste("interleaved,", nk))
    }
  }
})

test_that("without set.seed() the caller's stream simply continues", {
  local_rng()
  set.seed(11)
  runif(1)
  s0 <- rng_seed()
  a <- list(rs_draw("unif", 3L, 0, 0), rs_sample_int(6L, 6L, FALSE))
  s1 <- rng_seed()
  assign(".Random.seed", s0, envir = globalenv())
  b <- list(runif(3), sample.int(6))
  expect_identical(a, b)
  expect_identical(s1, rng_seed())
  # no .Random.seed at all: R seeds itself as for runif(), and writes the seed
  rm(".Random.seed", envir = globalenv())
  expect_length(rs_draw("unif", 2L, 0, 0), 2L)
  expect_true(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
  expect_length(get(".Random.seed", envir = globalenv()), 626L)
})

test_that("errors and panics after drawing write the RNG state back", {
  local_rng()
  for (how in c("error", "panic")) {
    set.seed(9)
    out <- capture.output(type = "message", expect_error(
      rust_call(rs_test_rng_fail(7L, how)),
      class = if (how == "error") "tidyABM_rust_error" else "tidyABM_rust_panic"))
    expect_identical(out, character())
    s1 <- rng_seed()
    set.seed(9)
    runif(7)
    expect_identical(s1, rng_seed())
  }
  # the next draws continue R's stream
  set.seed(9)
  try(rust_call(rs_test_rng_fail(3L, "panic")), silent = TRUE)
  a <- rs_draw("unif", 2L, 0, 0)
  set.seed(9)
  expect_identical(a, runif(5)[4:5])
})

test_that("R conditions raised while loading the RNG state pass through safely", {
  local_rng()
  # a broken .Random.seed: R warns and reseeds; under warn = 2 that is an error,
  # which must not unwind through Rust frames
  withr::local_options(warn = 2)
  msg <- function(expr) tryCatch(expr, error = conditionMessage)
  assign(".Random.seed", "broken", envir = globalenv())
  m_rust <- msg(rs_draw("unif", 1L, 0, 0))
  assign(".Random.seed", "broken", envir = globalenv())
  m_r <- msg(runif(1))
  rm(".Random.seed", envir = globalenv())
  expect_identical(m_rust, m_r)
  expect_match(m_rust, ".Random.seed", fixed = TRUE)
  # an exiting warning handler around a Rust call (R_pow warns for huge exponents)
  withr::local_options(warn = 0)
  expect_identical(tryCatch(rs_pow(-Inf, .Machine$double.xmax), warning = conditionMessage),
                   tryCatch((-Inf)^.Machine$double.xmax, warning = conditionMessage))
  # the session and the library are fine afterwards
  set.seed(1)
  a <- rs_draw("unif", 2L, 0, 0)
  set.seed(1)
  expect_identical(a, runif(2))
})

test_that("the run loop's own generator (tidyABM.rng = \"fast\") is reproducible and sound", {
  model <- abm_setup(agents = abm_agents(n = 20000, u = 0, z = 0, e = 0, b = 0L, money = 10L))
  go <- abm_go(
    abm_rules(u ~ runif(n()), z ~ rnorm(n(), 2, 3), e ~ rexp(n(), 2), b ~ rbinom(n(), 10, 0.3)),
    abm_match(pair = "random", role = list(giver = money > 0, receiver = TRUE)),
    abm_rules(money ~ if_else(.role == "giver", money - 1L, money + 1L)))
  run <- function(rng, seed, engine = "auto") {
    withr::local_options(tidyABM.rng = rng, tidyABM.engine = engine)
    abm_run(model, go, ticks = 3, seed = seed, record = "final", progress = FALSE)$agents
  }
  a <- run("fast", 1)
  expect_identical(run("fast", 1), a)
  expect_false(identical(run("fast", 2), a))
  # the loop draws from its own stream, not R's
  expect_false(identical(run("r", 1), a))
  # the R engine ignores the option
  expect_identical(run("fast", 1, "r"), run("r", 1, "r"))
  # the distributions R's would give (rbinom() still comes from R's stream)
  expect_true(all(a$u > 0 & a$u < 1))
  expect_equal(mean(a$u), 0.5, tolerance = 0.02)
  expect_equal(c(mean(a$z), sd(a$z)), c(2, 3), tolerance = 0.03)
  expect_equal(mean(a$e), 0.5, tolerance = 0.03)
  expect_equal(mean(a$b), 3, tolerance = 0.03)
  expect_identical(sum(a$money), 200000L)
})

test_that("tidyABM.rng must be \"fast\" or \"r\"", {
  withr::local_options(tidyABM.rng = "mt", tidyABM.engine = "auto")
  model <- abm_setup(agents = abm_agents(n = 5, x = 0))
  expect_error(abm_run(model, abm_go(abm_rules(x ~ runif(n()))), ticks = 1, progress = FALSE),
               class = "tidyABM_bad_rng")
})

test_that("fast mode: a Wealth-like model conserves money and repeats for a seed", {
  withr::local_options(tidyABM.rng = "fast", tidyABM.engine = "auto")
  model <- abm_setup(agents = abm_agents(n = 3000, money = 10L))
  go <- abm_go(
    abm_match(pair = "random", role = list(giver = money > 0, receiver = TRUE)),
    abm_rules(money ~ if_else(.role == "giver", money - 1L, money + 1L)))
  run <- function(seed) abm_run(model, go, ticks = 4, seed = seed, record = "final", progress = FALSE)$agents
  a <- run(3)
  expect_identical(run(3), a)
  expect_false(identical(run(4), a))
  expect_identical(sum(a$money), 3000L * 10L)
})

test_that("fast mode: random pairing pairs every agent exactly once, one_of never picks itself", {
  withr::local_options(tidyABM.rng = "fast", tidyABM.engine = "auto")
  n <- 2000L
  model <- abm_setup(agents = abm_agents(n = n, k = seq_len(n), pk = 0L))
  rnd <- abm_run(model, abm_go(abm_match(pair = "random"), abm_rules(pk ~ partner_k)),
                 ticks = 1, seed = 5, record = "final", progress = FALSE)$agents
  expect_false(anyNA(rnd$pk))
  expect_true(all(rnd$pk != rnd$k))
  expect_identical(rnd$pk[rnd$pk], rnd$k)
  one <- abm_run(model, abm_go(abm_match(pair = "one_of"), abm_rules(pk ~ partner_k)),
                 ticks = 3, seed = 5, record = "final", progress = FALSE)$agents
  expect_false(anyNA(one$pk))
  expect_true(all(one$pk != one$k))
  expect_true(all(one$pk %in% one$k))
})

test_that("a birth `when` with runif() over another group is reproducible under the fast generator", {
  model <- abm_setup(agents = list(a = abm_agents(n = 50, e = 5), b = abm_agents(n = 40, e = 5)))
  go <- abm_go(abm_birth(when = .group == "a" & runif(n()) <= 0.5))
  run <- function(rng, seed) {
    withr::local_options(tidyABM.rng = rng, tidyABM.engine = "auto")
    abm_run(model, go, ticks = 5, seed = seed, record = "final", progress = FALSE)$agents
  }
  a <- run("fast", 1)
  expect_identical(run("fast", 1), a)
  expect_false(identical(run("fast", 2), a))
  expect_gt(nrow(a), 90L)
})

test_that("draws after a match or by group are one per row, at their rows", {
  withr::local_options(tidyABM.engine = "rust", tidyABM.rng = "fast")
  n <- 20000
  world <- abm_setup(
    abm_agents(n = n, home = ~10 * seq_len(n), g = ~sample(500, n, TRUE), x = 0, y = 0),
    globals = list(k = 0.5), seed = 1
  )
  draw <- function(...) {
    abm_run(world, abm_go(...), ticks = 1, seed = 2, record = "final", progress = FALSE)$agents
  }
  fine <- function(a, cdf, ...) {
    z <- a$x - a$home
    expect_gt(suppressWarnings(stats::ks.test(z, cdf, ...)$p.value), 1e-4)
    # partners and neighbours in the table draw apart
    expect_lt(abs(stats::cor(z[seq(1, n, 2)], z[seq(2, n, 2)])), 0.05)
  }
  rules <- list(
    list(abm_rules(x ~ home + rnorm(n(), 0, k)), "pnorm", 0, 0.5),
    list(abm_rules(x ~ rnorm(n(), home, 0.5)), "pnorm", 0, 0.5),
    list(abm_rules(x ~ home + runif(n(), 0, k)), "punif", 0, 0.5),
    list(abm_rules(x ~ home + rexp(n(), 2)), "pexp", 2)
  )
  for (r in rules) {
    for (pair in c("random", "one_of")) {
      do.call(fine, c(list(draw(abm_match(pair = pair), abm_rules(y ~ partner_x), r[[1]])), r[-1]))
    }
  }
  fine(draw(abm_rules(x ~ home + rnorm(n(), 0, k), .by = g)), "pnorm", 0, 0.5)
  # the same seed gives the same run, the schedule reused or not
  go <- abm_go(abm_match(pair = "random"), abm_rules(y ~ partner_x), rules[[1]][[1]])
  run <- function() abm_run(world, go, ticks = 2, seed = 3, record = "final", progress = FALSE)$agents
  expect_identical(run(), run())
})

test_that("fast rbinom (inversion, popcount, BTRS, and vector recycling) matches Binomial(n, p)", {
  withr::local_options(tidyABM.engine = "rust", tidyABM.rng = "fast")
  n <- 30000L
  m <- abm_setup(agents = abm_agents(
    n = n,
    sz = ~rep(c(0L, 12L, 80L), length.out = n),
    pr = ~rep(c(0.5, 0.25, 0.7), length.out = n),
    b_inv = 0L, b_half = 0L, b_btrs = 0L, b_flip = 0L, b_zero = 0L, b_one = 0L, b_vec = 0L
  ))
  go <- abm_go(abm_rules(
    b_inv  ~ rbinom(n(), 8, 0.3),
    b_half ~ rbinom(n(), 16, 0.5),
    b_btrs ~ rbinom(n(), 60, 0.35),
    b_flip ~ rbinom(n(), 60, 0.8),
    b_zero ~ rbinom(n(), 10, 0),
    b_one  ~ rbinom(n(), 10, 1),
    b_vec  ~ rbinom(n(), sz, pr)
  ))
  a <- abm_run(m, go, ticks = 1, seed = 11, record = "final", progress = FALSE)$agents
  expect_identical(unique(a$b_zero), 0L)
  expect_identical(unique(a$b_one), 10L)
  expect_identical(unique(a$b_vec[a$sz == 0L]), 0L)

  check_binom <- function(x, size, prob) {
    expect_true(all(x >= 0L & x <= size))
    probs <- stats::dbinom(0:size, size, prob)
    keep <- probs * length(x) >= 20
    obs <- c(tabulate(x + 1L, size + 1L)[keep], sum(!((x + 1L) %in% which(keep))))
    exp_p <- c(probs[keep], 1 - sum(probs[keep]))
    if (tail(exp_p, 1L) * length(x) < 5) {
      obs <- c(head(obs, -2L), sum(tail(obs, 2L)))
      exp_p <- c(head(exp_p, -2L), sum(tail(exp_p, 2L)))
    }
    expect_gt(stats::chisq.test(obs, p = exp_p)$p.value, 1e-4)
  }
  check_binom(a$b_inv, 8L, 0.3)
  check_binom(a$b_half, 16L, 0.5)
  check_binom(a$b_btrs, 60L, 0.35)
  check_binom(a$b_flip, 60L, 0.8)
  check_binom(a$b_vec[a$sz == 12L], 12L, 0.25)
  check_binom(a$b_vec[a$sz == 80L], 80L, 0.7)
})
