# 25. Slime Mold Aggregation  (Resnick 1994, Turtles, Termites, and Traffic
#     Jams, MIT Press; Wilensky 1997, NetLogo Slime model)
#
# Chemotactic aggregation on a 30x30 Moore torus of patches. Each tick every
# amoeba cell deposits cAMP chemical on its patch, patches diffuse and evaporate
# cAMP, and cells step uphill toward higher cAMP (with small random wiggle).
#
# Reported: critical density transition as the number of cells increases from
# 50 to 500 — sparse populations remain dispersed while dense populations
# self-organise into tight chemotactic clusters (sharp jump in peak cAMP).

library(tidyABM)

slime <- abm_setup(
  agents = list(
    patches = abm_agents(camp = 0.0, camp_nbr = 0.0),
    cells   = abm_agents(n = n_cells)
  ),
  space   = abm_space(type = "grid", dims = c(30, 30), diagonals = TRUE,
                      torus = TRUE, on = "patches"),
  globals = list(n_cells = 300L, diff_rate = 0.5, evap = 0.90, wiggle = 0.3)
)

go <- abm_go(
  abm_tell(camp ~ 1.0, to = .cell, .resolve = "add", when = .group == "cells"),
  abm_neighbours(camp_nbr ~ mean(camp), .default = 0),
  abm_rules(camp ~ evap * ((1 - diff_rate) * camp + diff_rate * camp_nbr),
            when = .group == "patches"),
  abm_move(to = uphill(camp + runif(n(), 0, wiggle)), who = "cells")
)

sweep <- abm_run(
  slime, go, ticks = 150,
  params   = list(n_cells = c(50L, 150L, 300L, 500L)),
  reps     = 3, seed = 1,
  measures = list(
    max_camp = ~max(camp, na.rm = TRUE),
    sd_camp  = ~sd(camp, na.rm = TRUE)
  ),
  record = "globals", progress = FALSE
)

late <- sweep$model[sweep$model$tick > 100, ]
tab <- aggregate(cbind(max_camp, sd_camp) ~ n_cells, data = late, FUN = mean)
tab$max_camp <- round(tab$max_camp, 2)
tab$sd_camp  <- round(tab$sd_camp, 2)
cat("30x30 Moore torus, diff = 0.5, evap = 0.90, wiggle = 0.3, ticks 101-150, 3 seeds\n\n")
print(tab, row.names = FALSE)
cat("\n  Above critical cell density, positive chemotactic feedback concentrates\n")
cat("  cells into tight clusters (peak cAMP and spatial sd rise nonlinearly).\n")

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

snap <- abm_run(slime, go, ticks = 150, seed = 1, record = "final", progress = FALSE)
p <- abm_plot_lattice(snap, fill = camp, agents = TRUE) +
  scale_fill_viridis_c(option = "inferno") +
  labs(title = "Slime mold aggregation at tick 150 (300 cells on 30x30 torus)",
       subtitle = "Cells (points) aggregate on self-reinforcing cAMP peaks",
       fill = "cAMP")
print(p)
ggsave(fig_file("sp-25-slime-mold.png"), p, width = 6.2, height = 5.5,
       dpi = 150, bg = "white")
