test_that("rules inside abm_sequential see what the rule above wrote", {
  m <- abm_setup(agents = abm_agents(n = 5, a = 1, b = 0, c = 0))
  r <- abm_run(m, abm_go(abm_sequential(b ~ a + 1, c ~ b + 1)),
               ticks = 1, seed = 1)
  final <- r$agents[r$agents$tick == 1, ]
  expect_true(all(final$b == 2))
  expect_true(all(final$c == 3))   # 3, not 1: c saw the new b
})

test_that("abm_rules is still simultaneous", {
  m <- abm_setup(agents = abm_agents(n = 5, a = 1, b = 0, c = 0))
  r <- abm_run(m, abm_go(abm_rules(b ~ a + 1, c ~ b + 1)), ticks = 1, seed = 1)
  final <- r$agents[r$agents$tick == 1, ]
  expect_true(all(final$b == 2))
  expect_true(all(final$c == 1))   # c saw the old b
})

test_that("a sequential rule writing a global is still routed by its columns", {
  m <- abm_setup(
    agents = list(
      lenders = abm_agents(n = 2, lends = 1),
      savers  = abm_agents(n = 2, saves = 1)
    ),
    globals = list(pot = 0)
  )
  r <- abm_run(m, abm_go(abm_sequential(pot ~ pot + lends)), ticks = 1,
               seed = 1)
  # only the two lenders have `lends`, so the pot moved by 2 and not by 4
  expect_equal(r$model$pot[2], 2)
})

test_that("n() works inside abm_global", {
  m <- abm_setup(agents = abm_agents(n = 7, x = 2), globals = list(k = 0))
  r <- abm_run(m, abm_go(abm_global(k ~ n())), ticks = 1, seed = 1)
  expect_equal(r$model$k[2], 7L)
})

test_that("a sequential queue matches a plain R loop (types, NA, if, .order)", {
  n <- 30
  cd <- (seq_len(n) %% 7) / 2
  pos <- (seq_len(n) * 7L) %% 31L   # a permutation of 1:30
  m <- abm_setup(
    agents = abm_agents(n = n, cd = cd, pos = pos, c = 0, k = 0L, got = FALSE),
    globals = list(stock = 12, cnt = 0L)
  )
  go <- abm_go(abm_sequential(
    c ~ min(cd, stock),
    stock ~ stock - c,
    k ~ if (c > 0) k + 1L else k,
    got ~ if_else(c > 0, TRUE, NA),
    cnt ~ cnt + k,
    .order = pos
  ))
  r <- abm_run(m, go, ticks = 2, seed = 1)

  c <- rep(0, n); k <- rep(0L, n); got <- rep(FALSE, n); stock <- 12; cnt <- 0L
  for (t in 1:2) for (i in order(pos)) {
    c[i] <- min(cd[i], stock)
    stock <- stock - c[i]
    k[i] <- if (c[i] > 0) k[i] + 1L else k[i]
    got[i] <- if (c[i] > 0) TRUE else NA
    cnt <- cnt + k[i]
  }
  final <- r$agents[r$agents$tick == 2, ]
  final <- final[order(final$.id), ]
  expect_equal(final$c, c)
  expect_identical(final$k, k)
  expect_identical(final$got, got)
  expect_equal(r$model$stock[3], stock)
  expect_identical(r$model$cnt[3], cnt)
})
