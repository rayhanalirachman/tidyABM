# 22. Spatial Prisoner's Dilemma  (Nowak & May 1992, Nature 359: 826-829)
#
# Deterministic spatial Prisoner's Dilemma on a 40x40 Moore torus (8 neighbours
# plus self). Payoffs are R = 1, T = b, S = 0, P = 0; each tick every cell
# adopts the strategy of the highest-payoff neighbour in its Moore neighbourhood.
#
# Reported: cooperation share across temptation b in [1.5, 2.1] — unlike the
# well-mixed PD (where defectors always win for b > 1), spatial clustering
# sustains cooperators up to b = 2.0, with chaotic coexistence near b = 1.85.

library(tidyABM)

spd <- abm_setup(
  agents  = abm_agents(coop = ~runif(n) < 0.9, n_coop = 0L, payoff = 0,
                       best_pay = 0, best_coop = TRUE),
  space   = abm_space(type = "grid", dims = c(40, 40), diagonals = TRUE, torus = TRUE),
  globals = list(b = 1.85)
)

go <- abm_go(
  abm_neighbours(n_coop ~ sum(coop), .default = 0L),
  abm_rules(payoff ~ if_else(coop, n_coop + 1, b * n_coop)),
  abm_neighbours(
    best_pay  ~ max(payoff),
    best_coop ~ coop[which.max(payoff)]
  ),
  abm_rules(coop ~ if_else(best_pay > payoff, best_coop, coop))
)

sweep <- abm_run(
  spd, go, ticks = 80,
  params   = list(b = c(1.5, 1.7, 1.85, 1.95, 2.1)),
  seed     = 1,
  measures = list(coop_share = ~mean(coop)),
  record   = "globals", progress = FALSE
)

late <- sweep$model[sweep$model$tick > 50, ]
tab <- aggregate(coop_share ~ b, data = late, FUN = mean)
tab$coop_share <- round(tab$coop_share, 3)
cat("40x40 Moore torus, Nowak-May spatial PD (R=1, T=b, S=P=0), ticks 51-80\n\n")
print(tab, row.names = FALSE)
cat("\n  Spatial clustering sustains cooperators well past b = 1 (where well-mixed\n")
cat("  PD collapses to 0), with dynamic coexistence around b = 1.85.\n")

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

snap <- abm_run(spd, go, ticks = 80, seed = 1, record = "final", progress = FALSE)
p <- abm_plot_lattice(snap, fill = coop,
                      colours = c("FALSE" = "#D55E00", "TRUE" = "#0072B2")) +
  labs(title = "Nowak-May Spatial Prisoner's Dilemma (b = 1.85, tick 80)",
       subtitle = "40x40 Moore torus: cooperator clusters (blue) persist amid defectors (orange)",
       fill = "cooperator")
print(p)
ggsave(fig_file("sp-22-spatial-pd.png"), p, width = 6.2, height = 5.5,
       dpi = 150, bg = "white")
