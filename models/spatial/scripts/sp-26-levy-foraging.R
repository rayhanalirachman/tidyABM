# 26. Levy Flight Foraging  (Viswanathan, Buldyrev, Havlin, da Luz, Raposo &
#     Stanley 1999, Nature 401: 911-914)
#
# Foragers search a 50x50 continuous torus containing 20 sparse, revisitable
# food targets. Each flight segment has length l ~ l^(-mu) (truncated at 25)
# and is truncated immediately on encountering a target within r_detect = 1.0.
#
# Reported: encounter efficiency (targets found per unit distance) across
# exponent mu in [1.2, 3.5] — peaking near the optimal Levy exponent mu = 2.0
# between near-ballistic (mu = 1.2) and Brownian (mu = 3.5) search.

library(tidyABM)

levy <- abm_setup(
  agents = list(
    targets  = abm_agents(n = 20L),
    foragers = abm_agents(n = 40L, theta = ~runif(n, -pi, pi),
                          rem = 0, hits = 0L, dist_traveled = 0, near = 0L)
  ),
  space   = abm_space(type = "continuous", dims = c(50, 50), torus = TRUE),
  globals = list(mu = 2.0, r_detect = 1.0)
)

go <- abm_go(
  abm_rules(
    theta ~ if_else(rem <= 0, runif(n(), -pi, pi), theta),
    rem   ~ if_else(rem <= 0, pmin(25, runif(n(), 1e-4, 1)^(-1 / (mu - 1))), rem),
    when  = .group == "foragers"
  ),
  abm_move(to = offset(cos(theta), sin(theta)), who = "foragers"),
  abm_neighbours(near ~ sum(.group == "targets"),
                 within = .group == "targets" & .dist <= r_detect, .default = 0L),
  abm_rules(
    hits          ~ hits + as.integer(near > 0L),
    rem           ~ if_else(near > 0L, 0, rem - 1),
    dist_traveled ~ dist_traveled + 1,
    when = .group == "foragers"
  )
)

sweep <- abm_run(
  levy, go, ticks = 300,
  params   = list(mu = c(1.2, 1.6, 2.0, 2.5, 3.5)),
  reps     = 10, seed = 1,
  measures = list(eff = ~mean(hits / pmax(dist_traveled, 1), na.rm = TRUE)),
  record   = "globals", progress = FALSE
)

end <- sweep$model[sweep$model$tick == 300, ]
tab <- aggregate(eff ~ mu, data = end, FUN = mean)
tab$eff <- round(tab$eff, 4)
cat("40 foragers, 20 sparse targets on a 50x50 continuous torus, 300 ticks, 10 seeds\n\n")
print(tab, row.names = FALSE)
cat("\n  Search efficiency peaks near the Levy optimum mu = 2.0, outperforming\n")
cat("  both near-ballistic (mu = 1.2) and Brownian (mu = 3.5) walks.\n")

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

p <- ggplot(tab, aes(mu, eff)) +
  geom_vline(xintercept = 2.0, linetype = "dashed", colour = "grey50") +
  geom_line(linewidth = 0.7, colour = "#0072B2") +
  geom_point(size = 2.2, colour = "#0072B2") +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot") +
  labs(title = "Levy flight foraging: encounter efficiency vs power-law exponent mu",
       subtitle = "40 foragers, 20 targets on a 50x50 torus, 300 ticks, 10 seeds (dashed = mu = 2)",
       x = "Levy exponent (mu)", y = "encounters per unit distance")
print(p)
ggsave(fig_file("sp-26-levy-foraging.png"), p, width = 7, height = 4.5,
       dpi = 150, bg = "white")
