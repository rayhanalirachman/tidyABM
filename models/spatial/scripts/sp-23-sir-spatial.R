# 23. Spatial SIR Epidemic  (Grassberger 1983, Mathematical Biosciences 63:
#     157-172; Rhodes & Anderson 1996, Nature 381: 600-602)
#
# Discrete-time SIR on a 50x50 von Neumann lattice (4 neighbours). An infected
# site transmits independently with probability beta to each susceptible
# neighbour (so a site with k infected neighbours is infected with probability
# 1 - (1 - beta)^k) and recovers after 1 tick. This maps exactly onto 2-D
# square-lattice bond percolation, whose critical threshold is beta_c = 0.50.

library(tidyABM)

grid_sir <- abm_setup(
  agents  = abm_agents(state = ~if_else(.x == 25L & .y == 25L, "I", "S"), inf_nbr = 0L),
  space   = abm_space(type = "grid", dims = c(50, 50), diagonals = FALSE, torus = FALSE),
  globals = list(beta = 0.55)
)

go <- abm_go(
  abm_neighbours(inf_nbr ~ sum(state == "I"), .default = 0L),
  abm_rules(
    state ~ case_when(
      state == "I" ~ "R",
      state == "S" & inf_nbr > 0L & runif(n()) < 1 - (1 - beta)^inf_nbr ~ "I",
      TRUE ~ state
    )
  )
)

sweep <- abm_run(
  grid_sir, go, ticks = 120,
  params   = list(beta = c(0.35, 0.45, 0.50, 0.55, 0.65, 0.80)),
  reps     = 10, seed = 1,
  measures = list(attack_rate = ~mean(state != "S")),
  record   = "globals", progress = FALSE
)

end <- sweep$model[sweep$model$tick == 120, ]
tab <- aggregate(attack_rate ~ beta, data = end, FUN = mean)
tab$attack_rate <- round(tab$attack_rate, 3)
cat("50x50 open von Neumann lattice, 1-tick infectious period, 10 seeds\n\n")
print(tab, row.names = FALSE)
cat("\n  Final attack rate jumps sharply across the exact 2-D bond-percolation\n")
cat("  threshold beta_c = 0.50.\n")

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

p <- ggplot(tab, aes(beta, attack_rate)) +
  geom_vline(xintercept = 0.50, linetype = "dashed", colour = "grey50") +
  geom_line(linewidth = 0.7, colour = "#0072B2") +
  geom_point(size = 2.2, colour = "#0072B2") +
  scale_y_continuous(limits = c(0, 1)) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot") +
  labs(title = "Spatial SIR epidemic: phase transition at bond percolation beta_c = 0.50",
       subtitle = "50x50 von Neumann lattice, 1-tick recovery, 10 seeds (dashed = exact beta_c)",
       x = "per-contact transmission probability (beta)",
       y = "final attack rate (share ever infected)")
print(p)
ggsave(fig_file("sp-23-sir-spatial.png"), p, width = 7, height = 4.5,
       dpi = 150, bg = "white")
