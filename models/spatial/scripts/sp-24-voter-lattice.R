# 24. 2-D Voter Model Coarsening  (Clifford & Sudbury 1973, Biometrika 60:
#     581-588; Holley & Liggett 1975, Annals of Probability 3(4): 643-663)
#
# Binary opinions on a 50x50 von Neumann torus. Each tick half the sites copy
# a random neighbour's opinion (asynchronous/probabilistic update avoids
# bipartite checkerboard oscillation). In 2-D, domain boundaries coarsen slowly:
# the active interface density rho(t) decays logarithmically, ~ 1 / log(t).

library(tidyABM)

voter <- abm_setup(
  agents = abm_agents(op = ~sample(c(0L, 1L), n, replace = TRUE), diff_frac = 0.5),
  space  = abm_space(type = "grid", dims = c(50, 50), diagonals = FALSE, torus = TRUE)
)

go <- abm_go(
  abm_match(
    pair = "network",
    abm_rules(op ~ partner_op, when = !is.na(partner_op) & runif(n()) < 0.5)
  ),
  abm_neighbours(diff_frac ~ mean(op != own_op), .default = 0)
)

res <- abm_run(
  voter, go, ticks = 300, reps = 5, seed = 1,
  measures = list(interface = ~mean(diff_frac)),
  record   = "globals", progress = FALSE
)

agg <- aggregate(interface ~ tick, data = res$model, FUN = mean)
pts <- agg[agg$tick %in% c(1, 5, 20, 50, 100, 200, 300), ]
pts$interface <- round(pts$interface, 3)
cat("50x50 von Neumann torus, 5 seeds, active interface density rho(t)\n\n")
print(pts, row.names = FALSE)
cat("\n  Interface density decays from 0.500 (random) to ~0.22 by tick 300,\n")
cat("  following the slow logarithmic coarsening of the 2-D voter model.\n")

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

d <- agg[agg$tick >= 1, ]
p <- ggplot(d, aes(tick, interface)) +
  geom_line(linewidth = 0.8, colour = "#0072B2") +
  scale_x_log10() +
  scale_y_continuous(limits = c(0, 0.55)) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot") +
  labs(title = "2-D Voter Model: logarithmic coarsening of domain interfaces",
       subtitle = "50x50 von Neumann torus, 5 seeds (interface density vs log10 tick)",
       x = "tick (log10 scale)", y = "active interface density rho(t)")
print(p)
ggsave(fig_file("sp-24-voter-lattice.png"), p, width = 7, height = 4.5,
       dpi = 150, bg = "white")
