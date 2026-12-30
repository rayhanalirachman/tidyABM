# The Rust expression evaluator (migration phase 5): every formula it takes gives
# R's value bit for bit, draws R's stream in R's order, and declines wherever R
# would warn or error, so the R engine then says it itself.

rx_platform <- function() {
  info <- rs_info()
  paste0(info[["target_arch"]], "-", info[["target_os"]], ", long double ",
         info[["long_double_bytes"]], " bytes, ", R.version.string, ", dplyr ",
         utils::packageVersion("dplyr"))
}

# R's value of `e` over `data`, as the engine evaluates a rule: base eval() in a
# scope holding the globals and the engine's `n()`
rx_r_value <- function(e, data, globals, n) {
  env <- list2env(c(globals, list(n = function() n, if_else = dplyr::if_else, runif = stats::runif,
                                  case_when = dplyr::case_when, coalesce = dplyr::coalesce,
                                  rnorm = stats::rnorm, var = stats::var, pnorm = stats::pnorm,
                                  qnorm = stats::qnorm, plogis = stats::plogis, rgamma = stats::rgamma,
                                  rbeta = stats::rbeta, rgeom = stats::rgeom, sd = stats::sd,
                                  median = stats::median, quantile = stats::quantile,
                                  "%in%" = in_rowwise)),
                  parent = baseenv())
  warned <- FALSE
  val <- tryCatch(withCallingHandlers(eval(e, data, env), warning = function(w) {
    warned <<- TRUE
    invokeRestart("muffleWarning")
  }), error = function(err) structure(list(), class = "rx_r_error"))
  if (warned || inherits(val, "rx_r_error")) return(NULL)
  val
}

rx_rust_value <- function(e, data, globals, n) {
  cp <- rx_compile(e)
  if (is_rx_no(cp)) return(list(no = unclass(cp)))
  ins <- c(data, globals)[cp$syms]
  prog <- RxProgram$new(list(rx_bind(cp$ir, cp$syms)), -1L)
  out <- prog$eval(unname(ins), as.integer(n), as.integer(n), FALSE)
  if (is.null(out)) list(no = rs_rx_reason()) else list(value = out[[1]])
}

bits <- function(x) if (is.double(x)) sprintf("%016s", vapply(x, function(v) {
  paste(sprintf("%02x", rev(as.integer(writeBin(v, raw(), endian = "little")))), collapse = "")
}, "")) else format(x)

# a random formula over the columns d1 d2 (double), i1 (integer), l1 l2
# (logical), s1 (character) and the globals g1 (double), k1 (integer)
rx_random_expr <- function(depth, type = sample(c("num", "lgl", "chr"), 1, prob = c(5, 3, 1))) {
  leaf <- function(type) switch(type,
    num = sample(list(quote(d1), quote(d2), quote(i1), quote(g1), quote(k1), 2.5, -1, 0L,
                      3L, NA_real_, NA_integer_, 1e300, -0, Inf), 1)[[1]],
    lgl = sample(list(quote(l1), quote(l2), TRUE, FALSE, NA), 1)[[1]],
    chr = sample(list(quote(s1), "a", "b", NA_character_), 1)[[1]])
  if (depth <= 0 || stats::runif(1) < 0.25) return(leaf(type))
  sub <- function(t = type) rx_random_expr(depth - 1, t)
  switch(type,
    num = switch(sample(20, 1),
      call(sample(c("+", "-", "*", "/"), 1), sub(), sub()),
      call("-", sub()),
      call("if_else", sub("lgl"), sub(), sub()),
      call("case_when", call("~", sub("lgl"), sub()), call("~", sub("lgl"), sub()), .default = sub()),
      call(sample(c("pmin", "pmax"), 1), sub(), sub()),
      call(sample(c("exp", "log", "sqrt"), 1), sub()),
      call(sample(c("sum", "mean"), 1), sub()),
      quote(runif(n())),
      quote(n()),
      # FR3
      call("^", sub(), sub()),
      call(sample(c("abs", "cumsum", "round", "floor", "sign", "max", "as.integer"), 1), sub()),
      call("coalesce", sub(), sub()),
      call(sample(c("sum", "mean"), 1), sub(), na.rm = TRUE),
      call(sample(c("runif", "rnorm"), 1), quote(n()), sub(), sub()),
      call("sample", sample(list(quote(i1), quote(d2), 3L, quote(n())), 1)[[1]], quote(n()),
           replace = TRUE),
      call("[", sample(list(quote(d1), quote(i1), quote(d2)), 1)[[1]],
           quote(sample(n(), n(), replace = TRUE))),
      call(sample(c("%%", "%/%"), 1), sub(), sub()),
      # group 1 (shapes that keep the length or give one value)
      switch(sample(7, 1), call("rev", sub()), call("sort", sub(), decreasing = TRUE),
             call("order", sub()), call("prod", sub()), call("var", sub()),
             call("max", sub(), sub(), na.rm = TRUE), call("log", sub(), 2)),
      # group 2
      switch(sample(8, 1), call("match", sub(), sub()), call("sin", sub()), call("cos", sub()),
             call("tanh", sub()), call("pnorm", sub(), sub()), call("qnorm", sub()),
             call("plogis", sub(), sub(), sub(), lower.tail = FALSE),
             call("rep", sub(), length.out = quote(n()))),
      # group 3
      switch(sample(3, 1), call("rgamma", quote(n()), sub()), call("rbeta", quote(n()), sub(), sub()),
             call("rgeom", quote(n()), sub()))),
    lgl = switch(sample(8, 1),
      call(sample(c("<", ">", "<=", ">=", "==", "!="), 1), sub("num"), sub("num")),
      call(sample(c("==", "!="), 1), sub("chr"), sub("chr")),
      call(sample(c("&", "|"), 1), sub(), sub()),
      call("!", sub()),
      call("is.na", sub(sample(c("num", "chr", "lgl"), 1))),
      call("if_else", sub(), sub(), sub()),
      call("%in%", sub(sample(c("num", "chr"), 1)), sample(list(quote(c(1, 2.5, 3)),
           quote(c(-1L, 3L)), quote(c("a", NA)), quote(i1)), 1)[[1]]),
      call(sample(c("as.logical", "duplicated"), 1), sub(sample(c("num", "lgl"), 1)))),
    chr = switch(sample(3, 1),
      call("coalesce", sub(), sub()),
      call("if_else", sub("lgl"), sub(), sub()),
      call("case_when", call("~", sub("lgl"), sub()), .default = sub())))
}

test_that("random formulas give R's bits, R's draws, or a decline where R warns", {
  skip_on_cran()
  set.seed(20261120)
  n <- 12L
  cases <- if (identical(Sys.getenv("NOT_CRAN"), "true")) 3000L else 300L
  agree <- 0L
  declined <- 0L
  for (k in seq_len(cases)) {
    data <- list(
      d1 = sample(c(stats::rnorm(n, sd = 10), NA, NaN, Inf, -Inf, 0, -0, 1e-310), n, TRUE),
      d2 = stats::runif(n, -2, 5),
      i1 = sample(c(-3:3, NA, .Machine$integer.max, -.Machine$integer.max), n, TRUE),
      l1 = sample(c(TRUE, FALSE, NA), n, TRUE),
      l2 = stats::runif(n) < 0.5,
      s1 = sample(c("a", "b", "c", NA), n, TRUE))
    globals <- list(g1 = stats::rnorm(1), k1 = sample(c(2L, NA), 1))
    e <- rx_random_expr(4)
    seed <- sample.int(1e6, 1)
    set.seed(seed)
    r <- rx_r_value(e, data, globals, n)
    seed_r <- .Random.seed
    set.seed(seed)
    s <- rx_rust_value(e, data, globals, n)
    seed_s <- .Random.seed
    if (!is.null(s$no)) {
      declined <- declined + 1L
      next
    }
    where <- paste0("\n  platform: ", rx_platform(), "\n  formula: ", deparse1(e))
    expect(!is.null(r), paste0("Rust gave a value where R warned or failed", where))
    if (is.null(r)) next
    if (length(r) == 1L) r <- rep(r, n)
    same <- identical(r, s$value)
    if (!same && typeof(r) == typeof(s$value) && length(r) == length(s$value)) {
      i <- which(bits(r) != bits(s$value))[1]
      where <- paste0(where, "\n  first difference at row ", i, ": R ", bits(r)[i],
                      ", Rust ", bits(s$value)[i])
    }
    expect(same, paste0("values differ", where))
    expect(identical(seed_r, seed_s), paste0(".Random.seed differs", where))
    agree <- agree + same
  }
  # the evaluator covers most of what it is given (the rest R evaluates)
  expect_gt(agree, cases * 0.4)
})

test_that("the engine path matches the R engine on compiled rules (\"both\" compares each step)", {
  m <- abm_setup(
    agents = list(
      a = abm_agents(n = 30, x = ~stats::runif(n, -1, 3), k = ~sample(c(1L, NA, 4L), n, TRUE),
                     s = ~sample(c("u", "v"), n, TRUE), ok = TRUE),
      b = abm_agents(n = 20, x = ~stats::rnorm(n), k = 2L, s = "v", ok = FALSE)),
    globals = list(rate = 0.3, tot = 0), seed = 3)
  go <- abm_go(
    abm_rules(x ~ case_when(s == "u" & x > 1 ~ pmin(x, 2), is.na(k) ~ exp(x) / 10,
                            .default = if_else(ok, x - rate, log(x + 3))),
              k ~ k + 1L,
              ok ~ runif(n()) < rate | x > mean(x)),
    abm_global(tot ~ sum(x) / n(), cnt ~ sum(ok)))
  for (eng in c("rust", "both")) {
    withr::local_options(tidyABM.engine = "r")
    ref <- abm_run(m, go, ticks = 6, seed = 9)
    withr::local_options(tidyABM.engine = eng)
    expect_identical(abm_run(m, go, ticks = 6, seed = 9), ref)
  }
  cov <- rx_coverage(go)
  expect_true(all(cov$path == "rust"))
})

test_that("a compiled rule that would warn is left to R, which warns", {
  m <- abm_setup(agents = abm_agents(n = 5, x = c(1, 2, -3, 4, 5), i = .Machine$integer.max - 2L),
                 seed = 1)
  for (go in list(abm_go(abm_rules(y ~ log(x))), abm_go(abm_rules(i ~ i + 1L)))) {
    withr::local_options(tidyABM.engine = "r")
    w_r <- character()
    ref <- withCallingHandlers(abm_run(m, go, ticks = 2, seed = 1), warning = function(w) {
      w_r <<- c(w_r, conditionMessage(w)); invokeRestart("muffleWarning")
    })
    for (eng in c("rust", "both")) {
      withr::local_options(tidyABM.engine = eng)
      w_s <- character()
      got <- withCallingHandlers(abm_run(m, go, ticks = 2, seed = 1), warning = function(w) {
        w_s <<- c(w_s, conditionMessage(w)); invokeRestart("muffleWarning")
      })
      expect_identical(got, ref)
      expect_identical(w_s, w_r)
    }
  }
})

test_that("errors, masked functions and uncovered formulas are the R engine's", {
  m <- abm_setup(agents = abm_agents(n = 4, x = 1:4 / 2), seed = 1)
  bad <- abm_go(abm_rules(y ~ x + nope))
  withr::local_options(tidyABM.engine = "r")
  ref <- tryCatch(abm_run(m, bad, ticks = 1), error = function(e) conditionMessage(e))
  withr::local_options(tidyABM.engine = "rust")
  expect_identical(tryCatch(abm_run(m, bad, ticks = 1), error = function(e) conditionMessage(e)), ref)

  pmin <- function(...) base::pmax(...)
  masked <- abm_go(abm_rules(y ~ pmin(x, 1)))
  for (eng in c("rust", "both")) {
    withr::local_options(tidyABM.engine = "r")
    ref <- abm_run(m, masked, ticks = 1, seed = 1)
    withr::local_options(tidyABM.engine = eng)
    expect_identical(abm_run(m, masked, ticks = 1, seed = 1), ref)
  }
  # `.by` other than a name is R's (a name compiles; keys from a column are
  # left to R at run time)
  cov <- rx_coverage(abm_go(abm_rules(y ~ NROW(x)^2, z ~ NROW(x)),
                            abm_global(w ~ sum(x), .by = c(1, 2)), abm_global(w ~ sum(x), .by = j)))
  expect_identical(cov$path, c("r", "r", "r", "rust"))
  expect_match(cov$reason[[1]], "`NROW()` is not compiled yet", fixed = TRUE)
  expect_match(cov$reason[[3]], ".by", fixed = TRUE)
})

test_that("strings compare by identity, and non-ASCII strings are left to R", {
  m <- abm_setup(agents = abm_agents(n = 4, s = c("café", "b", NA, "café")), seed = 1)
  latin <- iconv("café", "UTF-8", "latin1")
  go <- abm_go(abm_rules(hit ~ s == latin, other ~ s != "b"))
  withr::local_options(tidyABM.engine = "r")
  ref <- abm_run(m, go, ticks = 1, record = "all")
  for (eng in c("rust", "both")) {
    withr::local_options(tidyABM.engine = eng)
    expect_identical(abm_run(m, go, ticks = 1, record = "all"), ref)
  }
})


test_that("native min()/max() match R and .rx_cache stays bounded", {
  m <- abm_setup(agents = abm_agents(n = 6,
                                     x = c(1.5, -2, 3, 0, 4, -1),
                                     k = c(2L, -5L, 1L, 0L, 4L, 3L),
                                     flag = c(TRUE, FALSE, TRUE, TRUE, FALSE, FALSE)),
                 seed = 1)
  go <- abm_go(
    abm_match(pair = "random"),
    abm_rules(
      mn_d ~ min(x, 0),
      mx_d ~ max(x, k, 1.5),
      mn_i ~ min(k, flag),
      mx_l ~ max(flag)
    )
  )
  expect_engines_agree(m, go, ticks = 3, seed = 2, what = "native min/max")
  # NA propagation and empty decline match R
  m_na <- abm_setup(agents = abm_agents(n = 4, x = c(1, NA_real_, 2, 3), k = c(1L, NA_integer_, 2L, 3L)))
  go_na <- abm_go(abm_rules(a ~ min(x), b ~ max(k)))
  expect_engines_agree(m_na, go_na, ticks = 1, seed = 1, what = "min/max NA")
  # fast-reject unknown call head matches rx_no format and stays bounded
  bad <- rx_compile(quote(unknown_fn(x + 1)))
  expect_true(is_rx_no(bad))
  expect_match(unclass(bad), "unknown_fn", fixed = TRUE)
  expect_true(length(.rx_cache) <= .rx_cache_max)
})

test_that("Tier 1 expression built-ins match R bit-for-bit", {
  # is.finite / is.infinite / is.nan / any / all / between / seq_len / seq_along
  m <- abm_setup(agents = abm_agents(
    n = 6,
    x = c(0, Inf, -Inf, NaN, NA_real_, 2.5),
    k = c(1L, NA_integer_, 3L, 0L, 5L, 2L),
    b = c(TRUE, FALSE, NA, TRUE, FALSE, NA),
    s = c("a", NA_character_, "b", "c", "d", "e")
  ), seed = 1)
  go <- abm_go(abm_rules(
    fd ~ is.finite(x), fi ~ is.finite(k), fl ~ is.finite(b), fs ~ is.finite(s),
    id ~ is.infinite(x), ii ~ is.infinite(k), is_ ~ is.infinite(s),
    nd ~ is.nan(x), ni ~ is.nan(k), ns ~ is.nan(s),
    a1 ~ any(b), a2 ~ any(b, na.rm = TRUE), a3 ~ all(b), a4 ~ all(b, na.rm = TRUE),
    bt ~ between(k, 1L, 3L), bt2 ~ between(x, 0, 3),
    sl ~ seq_len(n()), sa ~ seq_along(x)
  ))
  expect_engines_agree(m, go, ticks = 2, seed = 1, what = "Tier 1 unary/reduce/seq/between")
  expect_identical(.rl_last$stats[[2]], 0L)
  expect_identical(.rl_last$stats[[4]], 0L)

  # lazy base ifelse(): unused branch must NOT draw from RNG
  m_if <- abm_setup(agents = abm_agents(
    n = 8,
    p = c(TRUE, FALSE, NA, TRUE, FALSE, TRUE, FALSE, NA),
    t_all = TRUE, f_all = FALSE, na_all = NA,
    s = c("a", "b", "c", "d", "e", "f", "g", "h")
  ), seed = 2)
  go_if <- abm_go(abm_rules(
    v1 ~ ifelse(p, 1L, 2.5),
    v2 ~ ifelse(p, s, NA),
    v3 ~ ifelse(t_all, 1L, runif(n())),
    v4 ~ ifelse(f_all, runif(n()), 2L),
    v5 ~ ifelse(na_all, runif(n()), runif(n())),
    u  ~ runif(n())
  ))
  expect_engines_agree(m_if, go_if, ticks = 3, seed = 7, what = "Tier 1 lazy ifelse")
  expect_identical(.rl_last$stats[[2]], 0L)
  expect_identical(.rl_last$stats[[4]], 0L)

  # sample.int() and rbinom / rpois / rexp / rlnorm (n() and scalar 1)
  m_rng <- abm_setup(agents = abm_agents(n = 12, x = 0), seed = 3)
  go_rng <- abm_go(abm_rules(
    p1 ~ sample.int(n()),
    p2 ~ sample.int(n(), n(), replace = TRUE),
    rb ~ rbinom(n(), 5, 0.3),
    rb1 ~ rbinom(1, 4, 0.5),
    rp ~ rpois(n(), 2.5),
    rp1 ~ rpois(1, 3),
    re ~ rexp(n(), 0.5),
    re1 ~ rexp(1),
    rl ~ rlnorm(n(), 0.2, 0.4),
    rl1 ~ rlnorm(1)
  ))
  expect_engines_agree(m_rng, go_rng, ticks = 3, seed = 9, what = "Tier 1 sample.int & rdist")
  expect_identical(.rl_last$stats[[2]], 0L)
  expect_identical(.rl_last$stats[[4]], 0L)

  # invalid parameter declines to R (warning parity)
  go_bad <- abm_go(abm_rules(z ~ suppressWarnings(rexp(n(), 0))))
  expect_engines_agree(m_rng, go_bad, ticks = 1, seed = 1, what = "Tier 1 rdist decline")
})

test_that("weighted sample() and sample.int() match R bit-for-bit across all paths", {
  # Small replace = TRUE (descending sort + cumulative scan), ties and zeros
  m_small <- abm_setup(agents = abm_agents(
    n = 20, x = ~letters[1:20],
    w = ~c(0, 5, 0, 5, 5, 1, 1, 1, rep(2, 12)),
    wi = ~c(0L, 2L, 2L, 1L, rep(3L, 16))
  ), seed = 1)
  go_small <- abm_go(abm_rules(
    y1 ~ sample(x, n(), replace = TRUE, prob = w),
    y2 ~ sample.int(n(), n(), replace = TRUE, prob = w),
    y3 ~ sample(n(), n(), replace = TRUE, prob = wi),
    y4 ~ sample(x, 18L, replace = FALSE, prob = w)[1L]
  ))
  expect_engines_agree(m_small, go_small, ticks = 4, seed = 11, what = "weighted sample small")
  expect_identical(.rl_last$stats[[2]], 0L)
  expect_identical(.rl_last$stats[[4]], 0L)

  # Boundary n = 200 (cumulative scan) vs n = 201 and 500 (Walker alias)
  for (N in c(200L, 201L, 500L)) {
    mN <- abm_setup(agents = abm_agents(
      n = N, w = ~seq_len(n), w2 = ~c(rep(0, 20), rep(1, n - 20))
    ), seed = 1)
    goN <- abm_go(abm_rules(
      a ~ sample(w, n(), replace = TRUE, prob = w),
      b ~ sample.int(n(), n(), replace = TRUE, prob = w2)
    ))
    expect_engines_agree(mN, goN, ticks = 2, seed = 13, what = paste("weighted sample N =", N))
    expect_identical(.rl_last$stats[[2]], 0L)
    expect_identical(.rl_last$stats[[4]], 0L)
  }

  # replace = FALSE with ties, zeros, omitted size, and 1e-15 rounding edge
  m_nr <- abm_setup(agents = abm_agents(
    n = 5, w = c(1e-15, 1, 0, 0, 0), w2 = c(1, 2, 2, 1, 3),
    tag = c("a", "b", "c", "d", "e")
  ), seed = 1)
  go_nr <- abm_go(abm_rules(
    p1 ~ sample(tag, n(), replace = FALSE, prob = w2),
    p2 ~ sample(tag, prob = w2),
    p3 ~ sample(tag),
    p4 ~ sample.int(5L, 2L, replace = FALSE, prob = w)[1L]
  ))
  expect_engines_agree(m_nr, go_nr, ticks = 8, seed = 6, what = "weighted sample replace=FALSE")
  expect_identical(.rl_last$stats[[2]], 0L)
  expect_identical(.rl_last$stats[[4]], 0L)

  # Invalid prob vectors decline cleanly to R and raise R's own errors
  for (expr in list(
    quote(sample(tag, n(), replace = TRUE, prob = c(1, -1, 1, 1, 1))),
    quote(sample(tag, n(), replace = TRUE, prob = c(1, NA, 1, 1, 1))),
    quote(sample(tag, n(), replace = TRUE, prob = c(0, 0, 0, 0, 0))),
    quote(sample(tag, n(), replace = FALSE, prob = c(1, 0, 0, 0, 0))),
    quote(sample(tag, n(), replace = TRUE, prob = c(1, 2)))
  )) {
    go_err <- abm_go(abm_rules(z ~ !!expr))
    e_r <- tryCatch({ options(tidyABM.engine = "r"); abm_run(m_nr, go_err, ticks = 1, seed = 1); NULL },
                    error = function(e) conditionMessage(e))
    e_rs <- tryCatch({ options(tidyABM.engine = "auto"); abm_run(m_nr, go_err, ticks = 1, seed = 1); NULL },
                     error = function(e) conditionMessage(e))
    expect_identical(e_rs, e_r)
  }
})

test_that("the functions once computed by R give R's bits natively, or decline", {
  spec <- c(NA, NaN, -NaN, 0, -0, 1, -1, 0.5, -2.5, 3, Inf, -Inf, 1e-300, 4.9e-324, 1e300,
            -1e300, 2^53 + 2, 2^60, .Machine$double.xmax, 1e9 + 0.5)
  forms <- c("x^y", "x^2", "i^j", "i^2L", "x %% y", "x %/% y", "i %% j", "i %/% j", "x %% 3",
             "round(x)", "round(x, 2)", "round(x, y)", "round(x, i)", "signif(x, 3)", "signif(x, i)",
             "log(a, a)", "log(a, i)", "log(a)", "sqrt(a)", "log2(a)", "log10(a)", "floor(x)",
             "ceiling(x)", "trunc(x)", "sign(x)", "sign(i)", "cumsum(x)", "cumsum(i)", "cumprod(x)",
             "cumprod(i)", "cummax(x)", "cummin(x)", "cummax(i)", "median(x)", "median(i)",
             "median(b)", "median(x, na.rm = TRUE)", "var(x)", "var(x, y)", "var(x, na.rm = TRUE)",
             "var(i)", "sd(x)", "sd(x, na.rm = TRUE)", "quantile(x, names = FALSE)",
             "quantile(x, u, na.rm = TRUE, names = FALSE)", "quantile(i, 0.35, names = FALSE)",
             "which(b)", "which.min(x)", "which.max(x)", "which.max(i)", "unique(x)", "unique(i)",
             "isTRUE(b)", "bitwAnd(i, j)", "bitwAnd(x, 3)", "rank(x)", "rank(i, ties.method = 'min')",
             "rank(x, ties.method = 'max')", "rank(x, ties.method = 'first')", "max(table(i))",
             "max(table(x))")
  # the platform's math library: within the last bit
  loose <- c("exp(x)", "log1p(a)", "expm1(x)")
  withr::local_seed(11)
  native <- setNames(integer(length(forms) + 3L), c(forms, loose))
  for (n in rep(c(0:5, 8, 9, 17, 40), 8)) {
    pick <- function(v, p = 0.25) { k <- runif(n) < p; v[k] <- sample(spec, sum(k), TRUE); v }
    int <- function() as.integer(sample(c(NA, -.Machine$integer.max, -7:7, 100000L), n, TRUE))
    clean <- runif(1) < 0.5
    d <- list(x = if (clean) runif(n, -5, 5) else pick(runif(n, -1e3, 1e3)),
              y = if (clean) sample(-3:3, n, TRUE) + 0.5 else pick(runif(n, -5, 5)),
              i = if (clean) sample(1:6, n, TRUE) else int(), j = int(), a = runif(n, 0, 9),
              b = sample(c(TRUE, FALSE, if (!clean) NA), n, TRUE),
              u = sample(c(0, 0.25, 0.9, 1, NA, runif(3)), n, TRUE))
    for (s in names(native)) {
      e <- str2lang(s)
      r <- rx_r_value(e, d, list(), n)
      cp <- rx_compile(e)
      expect_false(is_rx_no(cp), label = s)
      prog <- RxProgram$new(list(rx_bind(cp$ir, cp$syms)), -1L)
      got <- prog$eval(unname(d[cp$syms]), as.integer(n),
                       as.integer(if (is.null(r)) n else length(r)), FALSE)
      if (is.null(got)) next
      # a value where R warns or errs would be the failure
      if (is.null(r)) {
        fail(paste(s, "gives a value where R does not"))
        next
      }
      native[[s]] <- native[[s]] + 1L
      if (s %in% loose) {
        expect_identical(got[[1]][!is.finite(r)], r[!is.finite(r)], label = s)
        expect_equal(got[[1]], r, tolerance = 1e-15, label = s)
      } else {
        expect_same_as_r(got[[1]], unname(r), paste0(s, ", n = ", n))
      }
    }
  }
  # (every one of them is native for most inputs, not merely declined)
  expect_identical(names(native)[native < 20L], character())
})

test_that("the later native functions give R's bits, or decline", {
  forms <- c("atan2(x, y)", "gamma(a)", "lgamma(a)", "digamma(a)", "factorial(i)", "lfactorial(i)",
             "beta(a, a)", "lbeta(a, 2)", "choose(i, j)", "choose(x, j)", "lchoose(i, j)",
             "xor(b, u > 0.5)", "dnorm(x, y, a)", "pnorm(x, y, a, lower.tail = FALSE)", "qlogis(u)",
             "dlogis(x)", "dunif(x, y, a)", "punif(u)", "qunif(u, y, a)", "dexp(a)", "pexp(a, a)",
             "qexp(u)", "dbinom(j, i, u)", "pbinom(j, i, u)", "qbinom(u, i, u)", "dpois(j, a)",
             "ppois(j, a)", "qpois(u, a)", "dgeom(j, u)", "pgeom(j, u)", "qgeom(u, u)",
             "dlnorm(a)", "plnorm(a)", "qlnorm(u)", "dbeta(u, a, a)", "pbeta(u, a, a)",
             "dgamma(a, a)", "pgamma(a, a)", "qgamma(u, a)",
             "1:k1", "x1:y1", "i1:j1", "seq(x1, y1, s1)", "seq(i1, j1, w1)", "seq(x)",
             "seq(x1, y1, length.out = k1)", "seq(i1, y1, length.out = w1)",
             "seq(x1, x1, length.out = w1)", "seq(i1, j1, length.out = w1)",
             "range(x)", "range(i, na.rm = TRUE)", "cor(x, y)", "cov(x, y)",
             "weighted.mean(x, a)", "weighted.mean(i, j, na.rm = TRUE)", "IQR(x)", "mad(x)",
             "anyNA(x)", "anyDuplicated(i)", "findInterval(x, sv)", "round(x, digits = 2)",
             "round(x)", "round(x * 5)", "round(y)",
             "cumany(b)", "cumall(b)", "cummean(x)", "cummean(i)", "lag(x)", "lead(i, 2)",
             "lag(i, default = 5L)", "first(x)", "last(i)", "nth(x, 2)", "row_number(x)",
             "min_rank(i)", "dense_rank(x)", "percent_rank(x)", "cume_dist(i)", "na_if(i, j)",
             "n_distinct(i)",
             "asin(u)", "acos(u)", "atan(x)", "sinh(x)", "cosh(x)", "asinh(x)", "acosh(a)",
             "atanh(u)")
  # the platform's math library (and cor() on 80-bit long double): within the last bit
  loose <- c("atan2(x, y)", "asin(u)", "acos(u)", "atan(x)", "sinh(x)", "cosh(x)", "asinh(x)",
             "acosh(a)", "atanh(u)", "cor(x, y)")
  dplyr_fns <- c("cumany", "cumall", "cummean", "lag", "lead", "first", "last", "nth",
                 "row_number", "min_rank", "dense_rank", "percent_rank", "cume_dist", "na_if",
                 "n_distinct")
  env <- list2env(mget(dplyr_fns, asNamespace("dplyr")), parent = asNamespace("stats"))
  spec <- c(NA, NaN, 0, -0, 1, -1, 0.5, -2.5, 3, Inf, -Inf, 1e-300, 1e300, 2^53 + 2, 100)
  withr::local_seed(13)
  native <- setNames(integer(length(forms)), forms)
  for (n in rep(c(0:5, 9, 17), 12)) {
    clean <- runif(1) < 0.6
    pick <- function(v, p = 0.2) { k <- !clean & runif(length(v)) < p; v[k] <- sample(spec, sum(k), TRUE); v }
    x1 <- sample(c(0, 1, -3, 0.5, 1e15), 1)
    k1 <- sample(c(0:6, 2.5), 1)
    # ends just short of a whole number of steps, and equal ones
    d <- list(x = pick(round(runif(n, -5, 5), 1)), y = pick(runif(n, -5, 5)),
              a = pick(runif(n, 0.1, 9)), u = pick(runif(n)),
              i = if (clean) sample(0:9, n, TRUE) else sample(c(NA, -3:9), n, TRUE),
              j = sample(c(if (!clean) NA, 0:6), n, TRUE),
              b = sample(c(TRUE, FALSE, if (!clean) NA), n, TRUE),
              sv = sort(round(runif(3, -4, 4), 1)),
              x1 = x1, y1 = x1 + sample(c(1, -1), 1) * (k1 + sample(c(0, 1, 1 - 1e-7, 1 - 1e-6), 1)),
              s1 = sample(c(1, -1, 0.25, 0.7), 1), k1 = k1, i1 = sample(-5:5, 1),
              j1 = sample(-5:5, 1), w1 = sample(1:4, 1))
    for (s in forms) {
      e <- str2lang(s)
      cp <- rx_compile(e)
      expect_false(is_rx_no(cp), label = s)
      warned <- FALSE
      r <- tryCatch(withCallingHandlers(eval(e, d, env), warning = function(w) {
        warned <<- TRUE
        invokeRestart("muffleWarning")
      }), error = function(err) structure(list(), class = "rx_r_error"))
      fine <- !warned && !inherits(r, "rx_r_error")
      prog <- RxProgram$new(list(rx_bind(cp$ir, cp$syms)), -1L)
      got <- prog$eval(unname(d[cp$syms]), as.integer(n),
                       as.integer(if (fine) length(r) else n), FALSE)
      if (is.null(got)) next
      # a value where R warns or errs would be the failure
      if (!fine) {
        fail(paste(s, "gives a value where R does not"))
        next
      }
      native[[s]] <- native[[s]] + 1L
      if (s %in% loose) {
        expect_equal(got[[1]], unname(r), tolerance = 1e-15, label = s)
      } else {
        expect_same_as_r(got[[1]], unname(r), paste0(s, ", n = ", n))
      }
    }
  }
  # (every one of them is native for some inputs, not merely declined)
  expect_identical(names(native)[native < 10L], character())
})

test_that("a model's own helpers are compiled in, and R gives the same", {
  gini <- function(x) {
    x <- sort(x)
    n <- length(x)
    if (n < 2 || sum(x) == 0) return(NA_real_)
    sum((2 * seq_len(n) - n - 1) * x) / (n * sum(x))
  }
  clamp <- function(x, lo = 0, hi = 1) pmin(pmax(x, lo), hi)
  half <- function(v) clamp(v / 2, hi = 3)
  scaled <- function(x, by) { m <- mean(x); m <- m + by; x / m }
  setup <- abm_setup(agents = abm_agents(n = 12, w = ~runif(n, 0, 4), x = 0),
                     globals = list(g = 0, k = 5))
  go <- abm_go(
    abm_rules(x ~ half(w) + clamp(w, hi = 2), w ~ scaled(w, g) + clamp(x) * runif(n())),
    abm_global(g ~ gini(w) + gini(w[w > 100 & FALSE | w > 1])))
  expect_equal(rx_coverage(go)$path, rep("rust", 3))
  run <- function(engine) {
    withr::local_options(tidyABM.engine = engine, tidyABM.rng = "r")
    abm_run(setup, go, ticks = 6, seed = 1,
            measures = list(a = ~gini(w), b = ~gini(w[w > 1e6]), c = ~sum(half(x)) + k))
  }
  r <- run("r")
  expect_equal(run("rust"), r, tolerance = 1e-12)
  expect_true(all(is.na(r$model$b)) && !anyNA(r$model$a))

  # left to R: draws, names from outside, `...`, a missing argument, recursion
  k0 <- 2
  noisy <- function(x) x + runif(1)
  drawn <- function(x) { sample <- sample(x, 1); sample }
  free <- function(x) x * k0
  dots <- function(...) sum(...)
  opt <- function(x = 1) x + 1
  again <- function(x) if (x > 0) again(x - 1) else x
  none <- rx_coverage(abm_go(abm_rules(b ~ free(x), c ~ dots(x), d ~ again(x),
                                       e ~ clamp(lo = 1), f ~ clamp(runif(1)),
                                       h ~ clamp({ u <- x; u }))))
  expect_equal(none$path, rep("r", 6))
  expect_equal(rx_coverage(abm_go(abm_rules(a ~ noisy(x), g ~ drawn(x))))$path, c("rust", "rust"))

  # a helper works on its own copy, and a wrong call is R's error
  first0 <- function(x) { x[[1]] <- 0; sum(x) }
  go <- abm_go(abm_rules(x ~ { v <- w; s <- first0(v); v + s }))
  expect_equal(rx_coverage(go)$path, "rust")
  one <- function(engine, go) {
    withr::local_options(tidyABM.engine = engine)
    abm_run(setup, go, ticks = 1, seed = 1)$agents$x
  }
  expect_equal(one("rust", go), one("r", go))
  wrong <- abm_go(abm_rules(x ~ w + opt(z = 1)))
  expect_error(one("rust", wrong), "unused argument")
})

test_that("a helper defined anew is used by the next run of the same go block", {
  withr::local_options(tidyABM.engine = "rust")
  f <- function(x) x + 1
  m <- function(x) sum(x)
  setup <- abm_setup(agents = abm_agents(n = 3, x = 0))
  go <- abm_go(abm_rules(x ~ f(x)))
  ms <- list(s = ~m(x))
  run <- function() abm_run(setup, go, ticks = 4, seed = 1, measures = ms)$model$s[[5]]
  expect_equal(c(run(), run()), c(12, 12))
  f <- function(x) x + 2
  expect_equal(run(), 24)
  m <- function(x) mean(x)
  expect_equal(run(), 8)
  f <- function(x) x + NROW(x)
  expect_equal(run(), 12)
  f <- function(x) x + 1
  expect_equal(run(), 4)
})

test_that("for loops, break/next, and local helper functions compile and agree with R", {
  withr::local_options(tidyABM.rng = "r")
  setup <- abm_setup(agents = abm_agents(n = 7, x = ~seq_len(n) / 3, y = 2, k = 3L),
                     globals = list(g = 2, z = 0))
  run1 <- function(go, eng) {
    withr::local_options(tidyABM.engine = eng)
    as.list(abm_run(setup, go, ticks = 4, seed = 1, progress = FALSE)$agents)
  }
  h <- function(x, a) {
    lo <- 0 * x; hi <- x
    for (i in 1:30) { mid <- (lo + hi) / 2; up <- mid^2 < a; lo[up] <- mid[up]; hi[!up] <- mid[!up] }
    lo
  }
  h2 <- function(x, a) { f <- function(u) a * u + b; b <- 3; for (i in seq_len(3)) x <- f(x) / 2; x }
  h3 <- function(x, a) { f <- function(a) a + x; g1 <- function(x) f(x); g1(a) + x }
  h3b <- function(x, a) { f <- function(u) u + q; q <- 2; g1 <- function(v) { q2 <- f(v); q2 * a }; g1(x) }
  h4 <- function(x, n) { s <- 0 * x; for (i in seq_len(n)) s <- s + i; s }
  h5 <- function(x, n) { for (i in seq_len(n)) q <- x; if (n > 0) q else x }
  h6 <- function(x) { s <- 0 * x; for (i in 1:3) for (j in seq_len(i)) s <- s + i * j * x; s }
  h7 <- function(x, a) { s <- 0; for (i in 1:4) s <- s + a; s }
  h8 <- function(v) { s <- 0; for (i in seq_along(v)) s <- s + v[[i]]; s }
  h9 <- function(x) { r <- x; for (i in 1:2) r <- r * 2; r }
  b1 <- function(v, a) { s <- 0; for (j in seq_along(v)) { if (v[j] > a) break; s <- s + v[j] }; s }
  b2 <- function(v, a) {
    s <- 0
    for (j in seq_along(v)) {
      if (v[j] < a) next
      for (q in 1:3) { if (q == 2) break; s <- s + q }
      s <- s + v[j]
    }
    s
  }
  b3 <- function(v, a) {
    o <- v
    for (j in seq_along(v)) { left <- min(a, o[j]); o[j] <- o[j] - left; a <- a - left; if (a <= 0) break }
    o
  }
  cases <- list(
    fixed = abm_go(abm_rules(y ~ h(x, g), .scope = "population")),
    closure = abm_go(abm_rules(x ~ h2(x, y))),
    closure_shadow = abm_go(abm_rules(x ~ h3(x, y))),
    closure_nested = abm_go(abm_rules(x ~ h3b(x, y))),
    zero = abm_go(abm_rules(y ~ h4(x, z))),
    unbound = abm_go(abm_rules(y ~ h5(x, z))),
    column = abm_go(abm_rules(y ~ { for (i in 1:3) { y2 <- x + 1; x <- y2 * 2 }; x }, .scope = "population")),
    loopvar = abm_go(abm_rules(y ~ { s <- 0 * x; for (k in c(1, 5)) { if (k > 2) s[k] <- k else s <- s + x }; s + k }, .scope = "population")),
    nested = abm_go(abm_rules(y ~ h6(x))),
    arg_once = abm_go(abm_rules(y ~ h7(x, x * 2 + 1))),
    global = abm_go(abm_global(z ~ h8(x)), abm_rules(y ~ z)),
    value = abm_go(abm_rules(y ~ if_else(x > 1, h9(x), 0))),
    brk = abm_go(abm_global(z ~ b1(x, g)), abm_rules(y ~ z)),
    nxt = abm_go(abm_global(z ~ b2(x, g / 2)), abm_rules(y ~ z)),
    put = abm_go(abm_rules(y ~ b3(x, g), .scope = "population"))
  )
  for (nm in names(cases)) {
    expect_identical(run1(cases[[nm]], "auto"), run1(cases[[nm]], "r"), info = nm)
  }
  expect_true(all(rx_coverage(cases$fixed)$path == "rust"))
  expect_true(all(rx_coverage(cases$brk)$path == "rust"))
  expect_true(all(rx_coverage(cases$put)$path == "rust"))
})

test_that("list globals and non-literal c() compile and agree with R", {
  withr::local_options(tidyABM.rng = "r")
  G <- list(
    g = 2, z = 0, v = list(c(1, 2, 3)), i = list(1:3), l = list(c(TRUE, NA)),
    s = list(c("a", "b")), nm = list(c(a = 1, b = 2)), f = list(factor(c("u", "w"))),
    d = list(as.Date("2020-01-01")), r = list(list(p = c(5, 6), q = 1L, sub = list(w = 9))),
    nul = list(NULL), two = list(1, c(4, 5)), m = list(matrix(1:4 / 2, 2)), e = list(numeric())
  )
  setup <- abm_setup(agents = abm_agents(n = 7, x = ~seq_len(n) / 3, y = 2, k = 3L), globals = G)
  run1 <- function(go, eng) {
    withr::local_options(tidyABM.engine = eng)
    tryCatch({
      o <- abm_run(setup, go, ticks = 4, seed = 1, progress = FALSE)
      list(as.list(o$agents), as.list(as.data.frame(o$model)))
    }, error = function(e) paste("ERR", conditionMessage(e)))
  }
  st <- function(...) abm_go(abm_global(...), abm_rules(y ~ z))
  cases <- list(
    read = abm_go(abm_rules(y ~ v[[1]][k] + x)),
    write = st(v ~ list(v[[1]] * 2), z ~ sum(v[[1]])),
    grow = st(v ~ list(c(v[[1]], sum(x))), z ~ length(v[[1]])),
    ring = st(v ~ list(c(tail(v[[1]], 2), g)), z ~ v[[1]][1]),
    rec = st(z ~ r[[1]]$p[2] + r[[1]]$q),
    recsub = st(z ~ r[[1]]$sub$w),
    recmiss = st(z ~ length(r[[1]]$zz)),
    second = st(z ~ two[[2]][2]),
    both = st(v ~ list(v[[1]] + 1), v ~ list(v[[1]] * 2), z ~ v[[1]][2]),
    read_old = st(z ~ v[[1]][1], v ~ list(v[[1]] + 1)),
    c_intdbl = st(v ~ list(c(i[[1]], 1.5)), z ~ sum(v[[1]])),
    c_lglint = st(i ~ list(c(l[[1]], 4L)), z ~ length(i[[1]])),
    c_str = st(s ~ list(c(s[[1]], "c")), z ~ length(s[[1]])),
    c_empty = st(v ~ list(c(e[[1]], 3L))),
    names = st(nm ~ list(nm[[1]] * 2), z ~ nm[[1]][2]),
    fac = st(f ~ list(c(f[[1]], f[[1]]))),
    date = st(d ~ list(c(d[[1]], d[[1]]))),
    mat = st(z ~ sum(m[[1]])),
    col = st(v ~ list(x + 1), z ~ v[[1]][7]),
    na = st(l ~ list(c(l[[1]], NA)), z ~ length(l[[1]])),
    draw = st(v ~ list(runif(1) + v[[1]]), z ~ v[[1]][1]),
    drawrule = abm_go(abm_rules(y ~ x + runif(n()) * v[[1]][1])),
    smp = abm_go(abm_rules(k ~ sample.int(3, n(), TRUE, prob = v[[1]]), .scope = "population"))
  )
  for (nm in names(cases)) {
    expect_identical(run1(cases[[nm]], "auto"), run1(cases[[nm]], "r"), info = nm)
  }
  expect_true(all(rx_coverage(cases$ring)$path == "rust"))
  expect_true(all(rx_coverage(cases$recsub)$path == "rust"))
})

test_that("helpers that draw and two-key order(x, y) compile and agree with R", {
  withr::local_options(tidyABM.rng = "r")
  setup <- abm_setup(
    agents = abm_agents(
      n = 10,
      x = ~c(2, 1, 2, NA, 1, 3, 2, 1, NA, 3),
      y = ~c(5, 2, 1, 4, NA, 1, 1, 2, 3, 2),
      z = 0
    )
  )
  jitter_h <- function(v, s = 0.5) {
    u <- runif(1)
    v + s * u
  }
  go_draw <- abm_go(abm_rules(z ~ jitter_h(y, 0.25)))
  expect_equal(rx_coverage(go_draw)$path, "rust")
  run1 <- function(go, eng) {
    withr::local_options(tidyABM.engine = eng)
    abm_run(setup, go, ticks = 2, seed = 3, progress = FALSE)$agents
  }
  expect_identical(run1(go_draw, "auto"), run1(go_draw, "r"))

  for (dec in c(FALSE, TRUE)) {
    for (nl in list(TRUE, FALSE, NA)) {
      go_ord <- if (identical(nl, NA)) {
        rlang::inject(abm_go(abm_global(s ~ sum(order(x, y, decreasing = !!dec, na.last = NA)))))
      } else {
        rlang::inject(abm_go(abm_rules(z ~ order(x, y, decreasing = !!dec, na.last = !!nl), .scope = "population")))
      }
      expect_equal(rx_coverage(go_ord)$path, "rust")
      expect_identical(run1(go_ord, "auto"), run1(go_ord, "r"))
    }
  }
})

test_that("`x[i] <- value` works out the value before the index, as R does", {
  setup <- abm_setup(agents = abm_agents(n = 6, x = ~as.numeric(1:6)))
  fs <- list(
    function(x) { i <- 1; x[i] <- (i <- i + 1); x },
    function(x) { i <- 1; x[[i]] <- (i <- i + 1); x },
    function(x) { i <- 5; x[(i <- 2)] <- i; x },
    function(x) { x[sample.int(6, 3)] <- x[sample.int(6, 3)]; x },
    function(x) { for (k in 1:3) x[sample.int(6, 2)] <- sample.int(9, 2); x })
  for (f in fs) {
    go <- abm_go(abm_rules(x ~ f(x)))
    expect_equal(rx_coverage(go)$path, "rust")
    one <- function(engine) {
      withr::local_options(tidyABM.engine = engine)
      abm_run(setup, go, ticks = 3, seed = 1)$agents$x
    }
    expect_equal(one("rust"), one("r"))
  }
})

test_that("a key of whole numbers held as doubles, with `NA`, groups and joins natively", {
  firm <- c(11, NA, 13, 11, 13, NA, 11, 12)
  world <- function(key) abm_setup(agents = list(
    hh = abm_agents(n = 10, firm = c(key, key[1:2]), x = ~runif(n), seat = 0, size = 0),
    firms = abm_agents(n = 3, staff = c(5, 6, 7))))
  go <- abm_go(
    abm_rules(seat ~ rank(.id), .by = firm),
    abm_rules(x ~ x + runif(n()) + sum(x), .by = firm),
    abm_neighbours(size ~ sum(staff), within = .id == own_firm),
    abm_neighbours(staff ~ n(), within = firm == own_.id),
    abm_neighbours(x ~ mean(x), within = firm == own_firm))
  one <- function(engine, key) {
    withr::local_options(tidyABM.engine = engine)
    abm_run(world(key), go, ticks = 3, seed = 1)$agents
  }
  want <- one("r", firm)
  in_r <- 0L
  step <- run_step
  local_mocked_bindings(run_step = function(...) {
    in_r <<- in_r + 1L
    step(...)
  })
  expect_equal(one("rust", firm), want)
  expect_identical(in_r, 0L)
  # a fraction, or a `NaN` beside the `NA`s, may take either path: the result is R's
  for (odd in list(replace(firm, 1, 11.5), replace(firm, 2, NaN), replace(firm, 1, 1e12))) {
    expect_equal(one("rust", odd), one("r", odd))
  }
})
