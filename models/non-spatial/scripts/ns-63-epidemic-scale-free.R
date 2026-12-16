# 63. Scale-Free Epidemic Threshold  (Pastor-Satorras & Vespignani 2001,
#     Physical Review Letters 86(14): 3200-3203)
#
# SIS epidemic on two 400-node networks with the same mean degree (<k> = 4):
# a Barabasi-Albert scale-free network vs a homogeneous Poisson (Erdos-Renyi)
# network. Each tick infected nodes recover with probability gamma = 0.5 and
# susceptible nodes with k infected neighbours catch infection with probability
# 1 - (1 - beta)^k.
#
# Reported: endemic prevalence across beta in [0.03, 0.24] — hubs sustain
# endemic infection on the scale-free network far below the Poisson threshold.

library(tidyABM)

net_sf <- abm_setup(
  agents  = abm_agents(n = 400L, infected = ~runif(n) < 0.1, inf_nbr = 0L),
  network = abm_network(type = "scale_free", degree = 4),
  globals = list(beta = 0.08, gamma = 0.5)
)

net_er <- abm_setup(
  agents  = abm_agents(n = 400L, infected = ~runif(n) < 0.1, inf_nbr = 0L),
  network = abm_network(type = "poisson", degree = 4),
  globals = list(beta = 0.08, gamma = 0.5)
)

go <- abm_go(
  abm_neighbours(inf_nbr ~ sum(infected), .default = 0L),
  abm_rules(
    infected ~ if_else(infected, runif(n()) >= gamma,
                       runif(n()) < 1 - (1 - beta)^inf_nbr)
  )
)

res_sf <- abm_run(
  net_sf, go, ticks = 150,
  params   = list(beta = c(0.03, 0.06, 0.10, 0.14, 0.20, 0.28)),
  reps     = 10, seed = 1,
  measures = list(prev = ~mean(infected)),
  record   = "globals", progress = FALSE
)

res_er <- abm_run(
  net_er, go, ticks = 150,
  params   = list(beta = c(0.03, 0.06, 0.10, 0.14, 0.20, 0.28)),
  reps     = 10, seed = 1,
  measures = list(prev = ~mean(infected)),
  record   = "globals", progress = FALSE
)

agg_sf <- aggregate(prev ~ beta, data = res_sf$model[res_sf$model$tick > 100, ], FUN = mean)
agg_er <- aggregate(prev ~ beta, data = res_er$model[res_er$model$tick > 100, ], FUN = mean)
tab <- data.frame(
  beta       = agg_sf$beta,
  scale_free = round(agg_sf$prev, 3),
  poisson_er = round(agg_er$prev, 3)
)
cat("400 nodes, mean degree 4, gamma = 0.5, ticks 101-150, 10 seeds\n\n")
print(tab, row.names = FALSE)
cat("\n  Scale-free hubs sustain endemic infection at low beta where the\n")
cat("  same-degree Poisson (ER) network dies out completely.\n")

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

d <- rbind(
  data.frame(beta = tab$beta, prev = tab$scale_free, network = "Scale-free (hubs)"),
  data.frame(beta = tab$beta, prev = tab$poisson_er, network = "Poisson / Erdos-Renyi")
)

p <- ggplot(d, aes(beta, prev, colour = network)) +
  geom_line(linewidth = 0.7) +
  geom_point(size = 2.2) +
  scale_colour_manual(values = c("#D55E00", "#0072B2")) +
  scale_y_continuous(limits = c(0, 0.7)) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot",
        legend.position = "bottom") +
  labs(title = "SIS epidemic threshold: scale-free vs Poisson networks",
       subtitle = "400 nodes, mean degree 4, gamma = 0.5, ticks 101-150, 10 seeds",
       x = "per-contact transmission probability (beta)",
       y = "endemic prevalence", colour = NULL)
print(p)
ggsave(fig_file("ns-63-epidemic-scale-free.png"), p, width = 7, height = 4.5,
       dpi = 150, bg = "white")
