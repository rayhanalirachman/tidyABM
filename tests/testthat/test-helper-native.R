# A model's own functions with loops, run by the interpreter in `helper.rs`: the
# value and the draws are R's, or it declines and R runs the function.

same_as_r <- function(f, ..., native = TRUE) {
  args <- list(...)
  w <- fn_native(f)
  expect_type(w, "closure")
  set.seed(7)
  want <- do.call(f, args)
  after <- .Random.seed
  set.seed(7)
  expect_identical(do.call(w, args), want)
  expect_identical(.Random.seed, after)
  # (the interpreter itself, without the way back to R)
  out <- body(w)[[2]][[3]][[1]](args)
  expect_identical(is.null(out), !native)
}

test_that("a matching loop gives R's value and draws", {
  market <- function(want, stock, price, k = 3) {
    got <- numeric(length(want))
    for (i in sample.int(length(want))) {
      seen <- sample.int(length(stock), k)
      for (f in seen[order(price[seen])]) {
        if (stock[f] <= 0) next
        q <- min(want[i] - got[i], stock[f])
        got[i] <- got[i] + q
        stock[f] <- stock[f] - q
        if (got[i] >= want[i]) break
      }
    }
    list(got = got, stock = stock)
  }
  same_as_r(market, c(2, 1, 4, 3, 2.5), c(3, 0, 5, 2), c(1, 0.5, 2, 1.5))
})

test_that("growing vectors, lists, strings and nested assignment follow R", {
  same_as_r(function(x, how) {
    out <- c()
    log <- list(n = 0, last = NULL, seen = list(a = c(1, 2)))
    for (v in x) {
      v <- switch(how, half = v / 2, twice = , double = v * 2, v)
      if (v > 3) out[length(out) + 1] <- v
      log$n <- log$n + 1
      log$seen$a[2] <- v
    }
    if (how != "half") log[["how"]] <- how
    list(out, log)
  }, c(1, 5, 9), "twice")
  same_as_r(function(n) {
    keep <- vector("list", n)
    for (i in seq_len(n)) keep[[i]] <- sample(c(4, 8, 15), 2)
    unlist(keep)
  }, 4)
})

test_that("apply functions and draws follow R", {
  m <- matrix(c(3, 1, 2, 9, 7, 8), 2)
  same_as_r(function(m) apply(m, 1, order), m)
  same_as_r(function(m) apply(m, 2, function(v) v / sum(v)), m)
  same_as_r(function(x) sapply(x, function(v) sum(rnorm(3, v))), 1:4)
  same_as_r(function(x) vapply(x, function(v) c(v, rpois(1, v)), numeric(2)), c(2, 5))
  same_as_r(function(n) replicate(n, mean(rexp(4, 2))), 3)
})

test_that("matrix products add as R's do", {
  # (whole numbers: exact whatever BLAS R was built with)
  m <- matrix(as.numeric(1:60), 3)
  same_as_r(function(m, x) {
    for (k in 1:2) x <- x + 1
    list(m %*% x, crossprod(m, m[, 1]), crossprod(m), m %*% t(m))
  }, m, as.numeric(1:20))
})

test_that("names and attributes R would keep are kept, or left to R", {
  m <- matrix(1:6 / 2, 2)
  add <- function(m, new) {
    for (i in 1:2) m <- cbind(m, new)
    m[, colSums(m) > 2, drop = FALSE]
  }
  same_as_r(add, m, c(1, 4))
  twice <- function(x) {
    for (i in 1) x <- x * 2
    x
  }
  same_as_r(twice, c(1, 2))
  same_as_r(twice, c(a = 1, b = 2), native = FALSE)
  same_as_r(twice, c(a = 1), native = FALSE)
  same_as_r(twice, structure(c(1, 2), note = "x"), native = FALSE)
  same_as_r(twice, c(1, NA))
  # (read only: nothing of the attribute is in the result)
  same_as_r(function(x) {
    s <- 0
    for (v in x) s <- s + v
    s
  }, structure(c(1, 2), note = "x"))
})

test_that("a function that cannot be read is left alone", {
  expect_null(fn_native(function(x) x + 1)) # (no loop: R is as fast)
  expect_null(fn_native(function(x) for (i in x) print(i)))
  expect_null(fn_native(function(x, ...) for (i in x) sum(...)))
})

test_that("a model gives the same run with its functions native", {
  hire <- function(wage, open) {
    job <- integer(length(wage))
    for (i in sample(length(wage))) {
      f <- which(open > 0)
      if (!length(f)) break
      job[i] <- if (length(f) == 1) f else sample(f, 1)
      open[job[i]] <- open[job[i]] - 1
    }
    job
  }
  world <- abm_setup(abm_agents(n = 30, wage = ~runif(n), job = 0L), globals = list(sum = 0), seed = 1)
  go <- abm_go(abm_rules(job ~ hire(wage, c(3, 0, 9, 4))), abm_global(sum ~ sum(job)))
  withr::local_options(tidyABM.rng = "r")
  run <- function(engine) {
    withr::with_options(list(tidyABM.engine = engine), abm_run(world, go, ticks = 5, seed = 2))
  }
  expect_identical(run("rust")$agents, run("r")$agents)
  # (the function was compiled: it is kept with the schedule)
  expect_true(any(vapply(as.list(go$.cache$helpers), function(h) is.list(h) && !is.null(h[[2]]), NA)))
})

test_that("a function is compiled again when one it calls is defined anew", {
  rate <- function(x) x * 2
  total <- function(x) {
    s <- 0
    for (v in x) s <- s + rate(v)
    s
  }
  world <- abm_setup(abm_agents(n = 4, x = 1), globals = list(y = 0), seed = 1)
  go <- abm_go(abm_global(y ~ total(x)))
  y <- function() utils::tail(abm_run(world, go, ticks = 1, seed = 1)$model$y, 1)
  expect_equal(y(), 8)
  rate <- function(x) x * 3
  expect_equal(y(), 12)
})
