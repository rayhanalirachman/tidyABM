# 49. The emergence of firms in a population of agents
#     (Axtell 1999, Brookings CSED WP 3; Axtell 2018, J. Econ. Dyn. Control)
library(tidyABM)

# Axtell (1999) closed-form optimal effort e* and utility u(e*) for an agent
# joining a firm whose other members supply `S` effort and which has `k`
# members (A = B = 1). Built as native AST expressions at setup time.
axtell_e <- function(S) rlang::expr({
  S_ <- !!S
  b_ <- 2 * theta * (S_ + 1) - 1
  pmax(0, pmin(1, (b_ + sqrt(b_^2 + 4 * theta * (1 + theta) * (1 + S_))) /
                 (2 * (1 + theta)) - S_))
})

axtell_u <- function(S, k) rlang::expr({
  S_ <- !!S
  b_ <- 2 * theta * (S_ + 1) - 1
  e_ <- pmax(0, pmin(1, (b_ + sqrt(b_^2 + 4 * theta * (1 + theta) * (1 + S_))) /
                       (2 * (1 + theta)) - S_))
  x_ <- S_ + e_
  ((x_ + x_^2) / (!!k))^theta * (1 - e_)^(1 - theta)
})

firms_world <- abm_setup(
  agents  = abm_agents(n = 500, theta = ~runif(n), effort = 0.2,
                       firm = ~seq_len(n), E = 0, sz = 1, paired = FALSE,
                       p_E = 0, p_sz = 1, p_firm = ~seq_len(n),
                       u_stay = 0, u_move = 0, u_solo = 0),
  network = abm_network(type = "regular", degree = 4),
  globals = list(active = 0.1)
)

go <- abm_go(
  # the one aggregate this model is made of: what my firm produces, and how
  # many of us there are to share it
  abm_rules(E ~ sum(effort), sz ~ n(), .by = firm),
  abm_rules(paired ~ FALSE),
  abm_match(pair = "network", eligible = runif(n()) < active,
    abm_rules(paired ~ !is.na(.partner),
              p_E    ~ partner_E,
              p_sz   ~ partner_sz,
              p_firm ~ partner_firm)),
  abm_rules(
    rlang::new_formula(quote(u_stay), axtell_u(quote(E - effort), quote(sz))),
    rlang::new_formula(quote(u_solo), axtell_u(0, 1)),
    rlang::new_formula(quote(u_move), axtell_u(quote(p_E), quote(p_sz + 1))),
    when = paired),
  abm_rules(
    firm ~ case_when(u_move >= u_stay & u_move >= u_solo ~ p_firm,
                     u_solo >= u_stay                    ~ .id,
                     TRUE                                ~ firm),
    when = paired),
  abm_rules(E2 ~ sum(effort) - effort, sz2 ~ n(), .by = firm),
  abm_rules(rlang::new_formula(quote(effort), axtell_e(quote(E2))),
            when = paired)
)

if (sys.nframe() == 0L) {
  cat("N = 500 agents, degree-4 friendship network, 400 periods, 5 seeds\n\n")
  cat(sprintf("%8s %8s %10s %10s %12s\n", "firms", "mean size", "biggest",
              "effort", "ccdf slope"))
  res <- abm_run(firms_world, go, ticks = 400, seed = 1, reps = 5,
                 record = "final")$agents
  out <- vapply(split(res, res$.rep), function(f) {
    sz <- sort(as.numeric(table(f$firm)), decreasing = TRUE)
    cd <- data.frame(x = log(sz), y = log(seq_along(sz) / length(sz)))
    cd <- cd[sz > 1, ]
    c(length(sz), mean(sz), max(sz), mean(f$effort),
      if (nrow(cd) > 3) -stats::coef(stats::lm(y ~ x, cd))[[2]] else NA_real_)
  }, numeric(5))
  o <- rowMeans(out)
  cat(sprintf("%8.0f %8.2f %10.0f %10.3f %12.2f\n", o[1], o[2], o[3], o[4], o[5]))

  cat("\nturnover: the biggest firm at 5 snapshots of one run\n")
  r <- abm_run(firms_world, go, ticks = 400, seed = 1, record = 80)
  r_fig <- r
  for (t in seq(80, 400, by = 80)) {
    f <- r$agents[r$agents$tick == t, ]
    tb <- sort(table(f$firm), decreasing = TRUE)
    cat(sprintf("  t = %3d   firm %-5s size %3d   firms %3d\n", t,
                names(tb)[1], tb[[1]], length(tb)))
  }

  # --- figure -------------------------------------------------------------
  # Final-state distribution: the firm-size CCDF on log-log axes, which is
  # where Axtell's power law is supposed to show as a straight line.
  library(ggplot2)

  .file <- grep("^--file=", commandArgs(), value = TRUE)
  source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

  f <- r_fig$agents[r_fig$agents$tick == max(r_fig$agents$tick), ]
  sz <- sort(as.numeric(table(f$firm)), decreasing = TRUE)
  d <- data.frame(size = sz, ccdf = seq_along(sz) / length(sz))
  d <- d[d$size > 1, ]

  fig <- ggplot(d, aes(size, ccdf)) +
    geom_point(size = 1.2, alpha = 0.7) +
    scale_x_log10() + scale_y_log10() +
    theme_minimal() +
    labs(title = "Emergence of firms: a heavy-tailed size distribution",
         subtitle = "500 agents, degree-4 friendship network, 400 periods",
         x = "firm size", y = "share of firms at least this big")
  print(fig)
  ggsave(fig_file("ns-49-emergence-of-firms.png"), fig, width = 6, height = 4,
         dpi = 120)
}
