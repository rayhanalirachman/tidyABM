# 52. Bank runs and the sequential service constraint
#     (Diamond & Dybvig 1983, J. Polit. Econ. 91: 401-419)
library(tidyABM)

bank <- abm_setup(
  agents  = abm_agents(n = 200, pos = ~sample(n), theta = ~runif(n),
                       belief = 0, ran = FALSE, paid = 0, dry = FALSE),
  globals = list(till = 100, impatient = 0.30, r1 = 1.2, liquid = 0.5,
                 memory = 0.8)
)

go_queue <- abm_go(
  abm_global(till ~ liquid * n()),
  abm_sequential(
    ran    ~ runif(1) < impatient | belief > theta,
    paid   ~ if_else(ran, pmin(r1, till), 0),
    till   ~ till - paid,
    dry    ~ till < r1,
    belief ~ memory * belief + (1 - memory) * as.numeric(dry),
    .order = pos)
)

go_shuffled <- abm_go(
  abm_global(till ~ liquid * n()),
  abm_sequential(
    ran    ~ runif(1) < impatient | belief > theta,
    paid   ~ if_else(ran, pmin(r1, till), 0),
    till   ~ till - paid,
    dry    ~ till < r1,
    belief ~ memory * belief + (1 - memory) * as.numeric(dry))
)

if (sys.nframe() == 0L) {
  # takes the impatient-shock levels as command-line arguments, so the sweep
  # can be split across sittings: Rscript m52_bankrun.R 0.44
  args <- commandArgs(trailingOnly = TRUE)
  shocks <- if (length(args)) as.numeric(args) else c(0.30, 0.36, 0.44, 0.52)
  cat("N = 200 depositors, 50 days, till = 0.5 N, r1 = 1.2\n")
  cat("the till serves 0.5 / 1.2 = 41.7% of them, which is the critical\n")
  cat("withdrawal rate\n\n")
  cat(sprintf("%-9s %6s %9s %8s %8s %8s %8s\n", "order", "shock", "run rate",
              "front", "2nd", "3rd", "back"))
  qs <- list(
    all = ~mean(ran),
    q1  = ~mean(ran[pos <= 50L]),
    q2  = ~mean(ran[pos >  50L & pos <= 100L]),
    q3  = ~mean(ran[pos > 100L & pos <= 150L]),
    q4  = ~mean(ran[pos > 150L]))
  res_q <- abm_run(bank, go_queue,    ticks = 50, seed = 1,
                   params = list(impatient = shocks), measures = qs,
                   record = "globals")$model
  res_s <- abm_run(bank, go_shuffled, ticks = 50, seed = 1,
                   params = list(impatient = shocks), measures = qs,
                   record = "globals")$model
  sweep <- list()
  for (t in shocks) {
    for (ord in c(TRUE, FALSE)) {
      res <- if (ord) res_q else res_s
      f <- res[res$impatient == t & res$tick > 30, ]
      o <- c(mean(f$q1), mean(f$q2), mean(f$q3), mean(f$q4))
      cat(sprintf("%-9s %6.2f %9.3f %8.3f %8.3f %8.3f %8.3f\n",
                  if (ord) "queue" else "shuffled", t, mean(f$all),
                  o[1], o[2], o[3], o[4]))
      sweep[[length(sweep) + 1]] <- data.frame(
        order = if (ord) "queue" else "shuffled", shock = t,
        quartile = factor(c("front", "2nd", "3rd", "back"),
                          levels = c("front", "2nd", "3rd", "back")),
        run_rate = o)
    }
  }
  sweep <- do.call(rbind, sweep)

  # --- figure -------------------------------------------------------------
  # Parameter sweep: the run rate by position in the queue. Sequential service
  # is the whole mechanism -- shuffling the queue flattens the gradient.
  library(ggplot2)

  .file <- grep("^--file=", commandArgs(), value = TRUE)
  source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

  fig <- ggplot(sweep, aes(shock, run_rate, colour = quartile)) +
    geom_line(linewidth = 0.7) + geom_point() +
    facet_wrap(~order) +
    theme_minimal() +
    labs(title = "Bank runs: where you stand in the queue decides whether you run",
         subtitle = "200 depositors, till = 0.5N, r1 = 1.2; the till serves 41.7%",
         x = "impatience shock", y = "run rate", colour = "queue position")
  print(fig)
  ggsave(fig_file("ns-52-bank-runs.png"), fig, width = 6, height = 4, dpi = 120)
}
