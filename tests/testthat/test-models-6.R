# Models 69 on, the ones planned in dev/model-roadmap.md, at reduced scale. The
# model is read from its corpus script, so the test runs what the page shows.
# `models/` is not part of the built package: this runs from the source tree only.

corpus_model <- function(file) {
  path <- test_path("..", "..", "models", file)
  skip_if_not(file.exists(path), "models/ is not in this tree")
  env <- new.env(parent = asNamespace("tidyABM"))
  for (e in parse(path)) {
    if ("abm_run" %in% all.names(e)) break
    if (!identical(e, quote(library(tidyABM)))) eval(e, env)
  }
  env
}

final <- function(result, by) {
  m <- result$model
  m[!duplicated(m[c(by, ".rep")], fromLast = TRUE), ]
}

# 69. DeGroot learning -------------------------------------------------------

test_that("DeGroot beliefs meet at the degree-weighted average", {
  m <- corpus_model("non-spatial/scripts/ns-69-degroot.R")
  r <- abm_run(m$world, m$go, ticks = 200, seed = 1, record = "final",
               progress = FALSE)$agents
  r <- r[r$tick == 200, ]
  exact <- sum((r$deg + 1) * r$b0) / sum(r$deg + 1)
  expect_gt(max(r$deg), 2 * mean(r$deg))
  expect_equal(r$belief, rep(exact, nrow(r)), tolerance = 1e-8)
})

# 70. Friedkin-Johnsen -------------------------------------------------------

test_that("Friedkin-Johnsen opinions settle on the exact fixed point", {
  m <- corpus_model("non-spatial/scripts/ns-70-friedkin-johnsen.R")
  r <- abm_run(m$world, m$go, ticks = 200, params = list(s = 0.75), seed = 1,
               record = "final", progress = FALSE)
  out <- m$fixed_point(r, 0.75)
  expect_lt(out$max_error, 1e-10)
  expect_lt(out$sd_end, out$sd_start / 2)
  expect_gt(out$sd_end, 0.02)
})

# 71. Relative agreement -----------------------------------------------------

test_that("uncertain moderates go to the extremes, certain ones stay", {
  m <- corpus_model("non-spatial/scripts/ns-71-relative-agreement.R")
  r <- abm_run(m$world, m$go, ticks = 300, params = list(U = c(0.2, 1.2)),
               reps = 6, seed = 1, record = "globals", progress = FALSE,
               measures = list(p = ~mean(x[!extremist] > 0.7),
                               q = ~mean(x[!extremist] < -0.7)))
  end <- final(r, "U")
  y <- tapply(end$p^2 + end$q^2, end$U, mean)
  expect_lt(y[["0.2"]], 0.1)
  expect_equal(y[["1.2"]], 0.5, tolerance = 0.1)
})

test_that("few extremists and high uncertainty give one extreme or the centre", {
  m <- corpus_model("non-spatial/scripts/ns-71-relative-agreement.R")
  r <- abm_run(m$world, m$go, ticks = 300, params = list(U = 1.8, pe = 0.05),
               reps = 30, seed = 1, record = "globals", progress = FALSE,
               measures = list(p = ~mean(x[!extremist] > 0.7),
                               q = ~mean(x[!extremist] < -0.7)))
  end <- final(r, "U")
  y <- end$p^2 + end$q^2
  expect_true(any(y > 0.8))
  expect_true(any(y < 0.1))
})

# 72. q-voter ----------------------------------------------------------------

test_that("one adviser keeps the odds, two hand the win to the majority", {
  m <- corpus_model("non-spatial/scripts/ns-72-q-voter.R")
  r <- abm_run(m$world, m$go, ticks = 3000, params = list(q = 1:2, x0 = 0.3),
               reps = 150, seed = 1, measures = list(share = ~mean(op)),
               record = "globals", until = ~mean(op) %in% c(0, 1),
               progress = FALSE)
  end <- final(r, "q")
  expect_true(all(end$share %in% c(0, 1)))
  win <- tapply(end$share, end$q, mean)
  expect_equal(win[["1"]], 0.3, tolerance = 0.4)   # 4 standard errors
  expect_lt(win[["2"]], 0.05)
})

# 73. Zealots ----------------------------------------------------------------

test_that("the free agents follow the Beta distribution the zealots set", {
  m <- corpus_model("non-spatial/scripts/ns-73-zealots.R")
  r <- abm_run(m$world, m$go, ticks = 40000,
               params = list(z1 = 16L, z0 = 16L), reps = 4, seed = 1,
               measures = list(free1 = ~mean(op[!zealot]),
                               held  = ~sum(op[zealot])),
               record = "globals", progress = FALSE)$model
  r <- r[r$tick > 4000, ]
  expect_true(all(r$held == 16))
  expect_equal(mean(r$free1), 0.5, tolerance = 0.1)
  expect_equal(sd(r$free1), sqrt(0.25 / 33), tolerance = 0.3)
})

# 74. CODA -------------------------------------------------------------------

test_that("CODA keeps a certain minority on a sparse network only", {
  m <- corpus_model("non-spatial/scripts/ns-74-coda.R")
  r <- abm_run(m$world, m$go, ticks = 300, reps = 6, seed = 1,
               params = list(net = "regular", k = c(4, 100)), record = "globals",
               measures = list(minority = ~min(mean(steps > 0), mean(steps < 0)),
                               distance = ~mean(abs(steps))),
               progress = FALSE)
  end <- final(r, "k")
  low <- tapply(end$minority, end$k, mean)
  expect_gt(low[["4"]], 0.2)
  expect_equal(low[["100"]], 0)
  expect_gt(min(end$distance), 50)
})

# 75. Assimilation and contrast ----------------------------------------------

test_that("the thresholds give uniformity, pluriformity and two camps", {
  m <- corpus_model("non-spatial/scripts/ns-75-assimilation-contrast.R")
  run <- function(u, t) {
    final(abm_run(m$world, m$go, ticks = 1500, params = list(u = u, t = t),
                  reps = 5, seed = 1, record = "globals", progress = FALSE,
                  measures = list(sd = ~sd(x), ends = ~mean(abs(x) > 0.95),
                                  groups = ~1 + sum(diff(sort(x)) > 0.1))), "u")
  }
  expect_true(all(run(1.2, 2)$groups == 1))
  expect_gt(mean(run(0.2, 2)$groups), 3)
  expect_gt(mean(run(0.4, 1.2)$ends), 0.6)
})

# 76. Constrained voter ------------------------------------------------------

test_that("centrists win as often as their initial share", {
  m <- corpus_model("non-spatial/scripts/ns-76-constrained-voter.R")
  r <- abm_run(m$world, m$go, ticks = 5000, params = list(z = 0.4), reps = 200,
               seed = 1, measures = list(centre = ~mean(op == 0)),
               record = "globals", until = ~mean(op == 0) %in% c(0, 1),
               progress = FALSE)
  end <- final(r, "z")
  expect_true(all(end$centre %in% c(0, 1)))
  expect_lt(abs(mean(end$centre) - 0.4), 0.14)     # 4 standard errors
})

# 77. Language death ---------------------------------------------------------

test_that("a language survives only from above its tipping point", {
  m <- corpus_model("non-spatial/scripts/ns-77-language-death.R")
  r <- abm_run(m$world, m$go, ticks = 3000, reps = 5, seed = 1,
               params = list(s = 0.4, x0 = c(0.65, 0.92)), record = "globals",
               until = ~x %in% c(0, 1), progress = FALSE)   # tipping point 0.787
  end <- final(r, "x0")
  expect_true(all(end$x[end$x0 == 0.65] == 0))
  expect_true(all(end$x[end$x0 == 0.92] == 1))
})

# Spatial 27. The AB model ---------------------------------------------------

test_that("bilinguals shorten the borders faster than the voter model does", {
  m <- corpus_model("spatial/scripts/sp-27-bilingual-ab.R")
  border <- function(go) {
    r <- abm_run(m$world, go, ticks = 200, seed = 1, record = "globals",
                 measures = list(border = ~mean(border)), progress = FALSE)$model
    r$border[r$tick == 200] / r$border[r$tick == 20]
  }
  expect_lt(border(m$go), 0.55)
  expect_gt(border(m$go_voter), 0.65)
})

# 78. Complex contagion ------------------------------------------------------

test_that("random ties speed a simple contagion and stop a complex one", {
  m <- corpus_model("non-spatial/scripts/ns-78-complex-contagion.R")
  e <- m$ring_with_swaps(1000, 4, 1, 1)
  expect_true(all(tabulate(c(e$from, e$to), 1000) == 8))
  spread <- function(p, threshold) {
    r <- abm_run(m$world(p, 1), m$go, ticks = 300, seed = 1, progress = FALSE,
                 params = list(threshold = threshold), record = "globals",
                 measures = list(share = ~mean(adopted)),
                 until = ~mean(adopted) >= 0.99)$model
    r[nrow(r), c("tick", "share")]
  }
  expect_equal(spread(0, 1)$tick, 124)
  expect_equal(spread(0, 2)$share, 0.99, tolerance = 0.02)
  expect_lt(spread(1, 1)$tick, 10)
  expect_lt(spread(1, 2)$share, 0.1)
})

# 79. Word of mouth ----------------------------------------------------------

test_that("weak ties carry news out of the circles", {
  m <- corpus_model("non-spatial/scripts/ns-79-word-of-mouth.R")
  r <- abm_run(m$world, m$go, ticks = 400, reps = 3, seed = 1,
               params = list(met = c(0L, 15L), ad = 0.0005), record = "globals",
               measures = list(share = ~mean(informed)),
               until = ~mean(informed) >= 0.95, progress = FALSE)
  t95 <- tapply(final(r, "met")$tick, final(r, "met")$met, mean)
  expect_gt(t95[["0"]], 5 * t95[["15"]])
})

# 80. Influence maximisation -------------------------------------------------

test_that("one starter on a ring reaches the exact number of agents", {
  m <- corpus_model("non-spatial/scripts/ns-80-influence-maximisation.R")
  r <- abm_run(m$world, m$go, ticks = 200, reps = 400, seed = 1,
               params = list(net = "ring", pick = "random", starters = 1L, p = 0.5),
               measures = list(reached = ~sum(active)), record = "globals",
               until = ~.tick > 0 & !any(new), progress = FALSE)
  expect_lt(abs(mean(final(r, "p")$reached) - 3), 0.4)   # 4 standard errors
})

test_that("well connected starters reach further than random ones", {
  m <- corpus_model("non-spatial/scripts/ns-80-influence-maximisation.R")
  r <- abm_run(m$world, m$go, ticks = 200, reps = 40, seed = 1,
               params = list(pick = c("random", "best connected"), starters = 5L),
               measures = list(reached = ~sum(active)), record = "globals",
               until = ~.tick > 0 & !any(new), progress = FALSE)
  reached <- tapply(final(r, "pick")$reached, final(r, "pick")$pick, mean)
  expect_gt(reached[["best connected"]], 2 * reached[["random"]])
})

# 81. Majority rule ----------------------------------------------------------

test_that("majority rule keeps the majority and is fast in large populations", {
  m <- corpus_model("non-spatial/scripts/ns-81-majority-rule.R")
  r <- abm_run(m$world, m$go, ticks = 300, reps = 40, seed = 1,
               params = list(size = c(120L, 7680L), x0 = 0.45),
               measures = list(share = ~mean(op)), record = "globals",
               until = ~mean(op) %in% c(0, 1), progress = FALSE)
  end <- final(r, "size")
  expect_true(all(end$share[end$size == 7680] == 0))
  expect_lt(mean(end$tick[end$size == 7680]), 3 * mean(end$tick[end$size == 120]))
})

# 82. Epistemic networks -----------------------------------------------------

test_that("a community that shares less finds the truth more often", {
  m <- corpus_model("non-spatial/scripts/ns-82-epistemic-networks.R")
  r <- abm_run(m$world, m$go, ticks = 1000, params = list(k = c(2, 8)),
               reps = 200, seed = 1, record = "globals",
               measures = list(using = ~mean(a / (a + b) > 0.5)),
               until = ~!any(a / (a + b) > 0.5), progress = FALSE)
  end <- final(r, "k")
  found <- tapply(end$using == 1, end$k, mean)
  expect_gt(found[["2"]], found[["8"]] + 0.15)
})
