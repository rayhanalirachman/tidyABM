# 61. Altruistic Punishment in Public Goods  (Fehr & Gachter 2002, Nature 415:
#     137-140; Boyd, Gintis, Bowles & Richerson 2003, PNAS 100(6): 3531-3535)
#
# Three-strategy public goods game: Cooperators (C) contribute 1, Punishers (P)
# contribute 1 and pay p_cost to fine each Defector (D) in their group by `fine`,
# and Defectors free-ride. Each tick agents form random groups (mean size 4),
# collect payoffs, imitate a random peer via Fermi rule, and mutate with rate mu.
#
# Reported: cooperation share across punishment fine in [0, 1.2] — without
# punishment free-riding collapses cooperation, while sufficient punishment
# sustains high cooperation.

library(tidyABM)

pgg <- abm_setup(
  agents = abm_agents(
    n      = 200L,
    strat  = ~sample(c("C", "P", "D"), n, replace = TRUE),
    grp    = 1L,
    payoff = 0
  ),
  globals = list(r_mult = 2.4, fine = 0.8, p_cost = 0.2, beta_im = 2.0, mu_mut = 0.01)
)

go <- abm_go(
  abm_rules(grp ~ sample.int(50L, n(), replace = TRUE)),
  abm_rules(
    payoff ~ r_mult * mean(strat != "D") - as.numeric(strat != "D") -
      if_else(strat == "D", fine * sum(strat == "P"), 0) -
      if_else(strat == "P", p_cost * sum(strat == "D"), 0),
    .by = grp
  ),
  abm_match(
    pair = "random",
    abm_rules(
      strat ~ if_else(runif(n()) < 1 / (1 + exp(-beta_im * (partner_payoff - payoff))),
                      partner_strat, strat),
      when = !is.na(partner_strat)
    )
  ),
  abm_rules(strat ~ sample(c("C", "P", "D"), n(), replace = TRUE),
            when = runif(n()) < mu_mut)
)

sweep <- abm_run(
  pgg, go, ticks = 300,
  params   = list(fine = c(0.0, 0.4, 0.8, 1.2)),
  reps     = 10, seed = 1,
  measures = list(coop = ~mean(strat != "D"), punish = ~mean(strat == "P")),
  record   = "globals", progress = FALSE
)

late <- sweep$model[sweep$model$tick > 200, ]
tab <- aggregate(cbind(coop, punish) ~ fine, data = late, FUN = mean)
tab$coop   <- round(tab$coop, 3)
tab$punish <- round(tab$punish, 3)
cat("200 agents, 50 random groups (mean size 4), r = 2.4, p_cost = 0.2, 10 seeds\n\n")
print(tab, row.names = FALSE)
cat("\n  Without punishment (fine = 0) cooperation collapses to ~1%; costly\n")
cat("  punishment restores cooperation once the fine outweighs free-riding.\n")

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

d <- rbind(
  data.frame(fine = tab$fine, share = tab$coop,   series = "Total cooperators (C + P)"),
  data.frame(fine = tab$fine, share = tab$punish, series = "Altruistic punishers (P)")
)

p <- ggplot(d, aes(fine, share, colour = series)) +
  geom_line(linewidth = 0.7) +
  geom_point(size = 2.2) +
  scale_colour_manual(values = c("#0072B2", "#D55E00")) +
  scale_y_continuous(limits = c(0, 1)) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot",
        legend.position = "bottom") +
  labs(title = "Altruistic punishment sustains cooperation in public goods",
       subtitle = "200 agents, 50 groups, r = 2.4, punishment cost = 0.2, ticks 201-300, 10 seeds",
       x = "punishment fine per punisher", y = "population share", colour = NULL)
print(p)
ggsave(fig_file("ns-61-altruistic-punishment.png"), p, width = 7, height = 4.5,
       dpi = 150, bg = "white")
