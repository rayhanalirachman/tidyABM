# 41. Minority Game (Challet & Zhang 1997, Physica A 246: 407-418)
#
# An odd number of agents each pick one of two sides. Whoever ends up on the
# smaller side wins. There is no equilibrium to settle into -- if everyone
# predicts the same thing, everyone is wrong -- so agents use inductive rules
# instead: each holds S strategies, a strategy being a lookup table from the
# last m winning sides to a prediction, and plays whichever of its strategies
# has scored best so far.
#
# A strategy table is 2^m entries long and each agent holds two of them. Storing
# the static strategy tables as flat integer vectors in `globals` (indexed by
# `(history - 1L) * n() + .id`) and keeping each agent's two scores as scalar
# columns lets every step run natively without list columns.
#
# Reported: the volatility curve. sigma^2/N against alpha = 2^m/N is U-shaped
# with a minimum near alpha_c ~ 0.34, falling *below* the random-choice
# benchmark sigma^2/N = 1 there -- agents coordinate better than chance -- and
# rising back to 1 as alpha grows. Below alpha_c the crowd all reads the same
# signal and sigma^2/N blows up well above 1.

library(tidyABM)

mg <- function(m = 5L, n = 101L) {
  n_hist <- as.integer(2L^m)
  abm_setup(
    agents  = abm_agents(n = n, score_1 = 0, score_2 = 0, action = 0L),
    globals = list(
      m = as.integer(m), history = 1L, attendance = 0L,
      strat1 = sample(0:1, n * n_hist, replace = TRUE),
      strat2 = sample(0:1, n * n_hist, replace = TRUE)
    )
  )
}

go <- abm_go(
  # look up what each strategy predicts for the current history, then play the
  # higher-scoring one (ties broken in favour of strategy 1)
  abm_rules(a1 ~ strat1[(history - 1L) * n() + .id],
            a2 ~ strat2[(history - 1L) * n() + .id]),
  abm_rules(action ~ if_else(score_1 >= score_2, a1, a2)),

  # A = number choosing side 1; the minority side is the one with fewer
  abm_global(attendance ~ sum(action)),

  # every strategy is scored on what it *would* have predicted
  abm_rules(
    score_1 ~ score_1 + if_else(a1 == as.integer(attendance < n() / 2), 1, -1),
    score_2 ~ score_2 + if_else(a2 == as.integer(attendance < n() / 2), 1, -1)),

  # the shared memory: the last m winning sides, as a base-2 index
  abm_global(history ~ (bitwAnd(history - 1L, as.integer(2L^(m - 1L)) - 1L) * 2L +
                        as.integer(attendance < n() / 2)) + 1L)
)

if (sys.nframe() == 0L) {
  n <- 101
  ticks <- 2000
  ms <- c(2L, 3L, 4L, 5L, 6L, 8L, 10L)
  # cores = 1 avoids serialising the large static strategy vectors across workers
  res <- abm_run(mg, go, ticks = ticks, seed = 1,
                 params = list(m = ms), record = "globals", cores = 1)$model
  cat(sprintf("%4s %8s %12s  %s\n", "m", "alpha", "sigma^2/N", ""))
  sweep <- do.call(rbind, lapply(ms, function(m) {
    g <- res[res$m == m, ]
    # A(t) is the sum of +/-1 actions, so it is 2 * (count on side 1) - N.
    # That normalisation is what makes random play sit at sigma^2/N = 1.
    a_ser <- 2 * g$attendance[g$tick > ticks / 2] - n
    v <- stats::var(a_ser) / n
    a <- 2^m / n
    cat(sprintf("%4d %8.3f %12.2f  %s\n", m, a, v,
                strrep("#", max(1, round(min(v, 12) * 3)))))
    data.frame(m = m, alpha = a, volatility = v)
  }))
  cat("\nrandom-choice benchmark is sigma^2/N = 1; the minimum should sit near alpha = 0.34\n")

  # --- figure -------------------------------------------------------------
  # Parameter sweep: the volatility curve, on log axes, against the
  # random-choice benchmark and the critical alpha.
  library(ggplot2)

  .file <- grep("^--file=", commandArgs(), value = TRUE)
  source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

  fig <- ggplot(sweep, aes(alpha, volatility)) +
    geom_hline(yintercept = 1, linetype = "dashed", colour = "grey50") +
    geom_vline(xintercept = 0.34, linetype = "dotted", colour = "grey50") +
    geom_line(linewidth = 0.7) + geom_point() +
    scale_x_log10() + scale_y_log10() +
    theme_minimal() +
    labs(title = "Minority game: the volatility curve dips below chance",
         subtitle = "N = 101, 2 strategies each; dashed = random play, dotted = alpha_c",
         x = "alpha = 2^m / N", y = "sigma^2 / N")
  print(fig)
  ggsave(fig_file("ns-41-minority-game.png"), fig, width = 6, height = 4,
         dpi = 120)
}
