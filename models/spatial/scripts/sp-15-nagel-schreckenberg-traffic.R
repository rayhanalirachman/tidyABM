# 15. Nagel-Schreckenberg Traffic  (Nagel & Schreckenberg 1992,
#     Journal de Physique I 2(12): 2221-2229)
#
# Single-lane cellular-automaton traffic on a 1-D periodic ring road of
# length L = 200. Each tick every car:
#   1. accelerates by 1 up to v_max = 5
#   2. brakes to the empty-cell gap ahead
#   3. randomly slows by 1 with probability p_slow = 0.3
#   4. moves forward by v cells on the ring
#
# Reported: the fundamental diagram — mean speed v and traffic flow
# J = density * mean_v across densities from 0.05 to 0.70, showing the
# transition from free flow to spontaneous phantom traffic jams.

library(tidyABM)

road <- abm_setup(
  agents = abm_agents(
    n      = car_n,
    init_x = ~sample(seq(0, L - 1), n),
    placed = FALSE,
    v      = 0L,
    gap    = 0
  ),
  space   = abm_space(type = "continuous", dims = 200, torus = TRUE),
  globals = list(L = 200, car_n = 40L, v_max = 5L, p_slow = 0.3)
)

go <- abm_go(
  abm_move(to = offset(init_x - .x), when = !placed),
  abm_rules(placed ~ TRUE, when = !placed),
  abm_neighbours(
    gap ~ min(if_else(.x > own_.x, .x - own_.x, .x - own_.x + L)) - 1,
    within = .id != own_.id
  ),
  abm_rules(
    v ~ pmax(0L, pmin(pmin(v + 1L, v_max), as.integer(gap)) -
               as.integer(runif(n()) < p_slow))
  ),
  abm_move(to = offset(v))
)

sweep <- abm_run(
  road, go, ticks = 300,
  params   = list(car_n = c(10L, 20L, 30L, 40L, 60L, 80L, 100L, 140L)),
  reps     = 3, seed = 1,
  measures = list(mean_v = ~mean(v)),
  record   = "globals", progress = FALSE
)

cat("Nagel-Schreckenberg ring road: L = 200, v_max = 5, p_slow = 0.3, 300 ticks, 3 seeds\n\n")
late <- sweep$model[sweep$model$tick > 150, ]
ns <- sort(unique(late$car_n))
tab <- data.frame(
  density = ns / 200,
  mean_v  = round(vapply(ns, function(k) mean(late$mean_v[late$car_n == k]), numeric(1)), 3)
)
tab$flow <- round(tab$density * tab$mean_v, 3)
print(tab, row.names = FALSE)
cat("\n  Flow J = density * mean_v rises linearly in free flow (v ~ v_max - p_slow = 4.7),\n")
cat("  peaks near density 0.15-0.20, and falls as spontaneous phantom jams form.\n")

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

p <- ggplot(tab, aes(density, flow)) +
  geom_line(linewidth = 0.7, colour = "#0072B2") +
  geom_point(size = 2, colour = "#0072B2") +
  scale_x_continuous(limits = c(0, 0.75)) +
  scale_y_continuous(limits = c(0, 0.7)) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot") +
  labs(title = "Nagel-Schreckenberg traffic: fundamental diagram",
       subtitle = "L = 200 ring road, v_max = 5, p_slow = 0.3, 3 seeds (ticks 151-300)",
       x = "car density (rho = N / L)", y = "traffic flow (J = rho * mean v)")
print(p)
ggsave(fig_file("sp-15-nagel-schreckenberg-traffic.png"), p, width = 7, height = 4.5,
       dpi = 150, bg = "white")
