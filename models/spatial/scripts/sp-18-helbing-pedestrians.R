# 18. Social Force Pedestrians  (Helbing & Molnar 1995, Physical Review E
#     51(5): 4282-4286; Helbing, Farkas & Vicsek 2000, Nature 407: 487-490)
#
# Counter-flowing pedestrians in a 24 x 6 cylindrical corridor (periodic x,
# hard walls at y = 0 and y = 6). Half walk right (dir = +1), half walk left
# (dir = -1), subject to a goal driving force toward v0 * dir, exponential
# social repulsion from neighbours within r_int, and wall repulsion.
#
# Reported: lane segregation (share of same-direction pedestrians within the
# same horizontal band |dy| < 1) and flow efficiency (mean progress / v0) as
# social repulsion A turns on.

library(tidyABM)

corridor <- abm_setup(
  agents = abm_agents(
    n         = 80L,
    dir       = ~rep(c(1, -1), length.out = n),
    vx        = 0, vy = 0,
    fx        = 0, fy = 0,
    same_lane = 0.5
  ),
  space   = abm_space(type = "continuous", dims = c(24, 6), torus = c(TRUE, FALSE)),
  globals = list(L = 24, H = 6, v0 = 0.6, tau = 0.5, A = 1.5, B = 0.8,
                 r_int = 2.5, step_dt = 0.25)
)

go <- abm_go(
  abm_neighbours(
    fx ~ sum(A * exp(-.dist / B) * (-.dx) / pmax(.dist, 0.1)),
    fy ~ sum(A * exp(-.dist / B) * (-.dy) / pmax(.dist, 0.1)),
    within = .id != own_.id & .dist <= r_int, .default = 0
  ),
  abm_neighbours(
    same_lane ~ mean(dir == own_dir),
    within = .id != own_.id & abs(.y - own_.y) < 0.8, .default = 0.5
  ),
  abm_rules(
    vx ~ vx + step_dt * ((v0 * dir - vx) / tau + fx),
    vy ~ vy + step_dt * (-vy / tau + fy +
                         A * exp(-.y / 0.4) - A * exp(-(H - .y) / 0.4))
  ),
  abm_move(to = offset(step_dt * vx, step_dt * vy))
)

sweep <- abm_run(
  corridor, go, ticks = 300,
  params   = list(A = c(0.0, 0.5, 1.5, 3.0)),
  reps     = 3, seed = 1,
  measures = list(
    lane_order = ~mean(same_lane),
    efficiency = ~mean(vx * dir) / v0
  ),
  record = "globals", progress = FALSE
)

late <- sweep$model[sweep$model$tick > 200, ]
tab <- aggregate(cbind(lane_order, efficiency) ~ A, data = late, FUN = mean)
tab$lane_order <- round(tab$lane_order, 3)
tab$efficiency <- round(tab$efficiency, 3)
cat("80 counter-flowing pedestrians in a 24x6 corridor (torus x, walls y), 300 ticks, 3 seeds\n\n")
print(tab, row.names = FALSE)
cat("\n  Without repulsion (A = 0) pedestrians pass through each other at random\n")
cat("  (lane_order ~ 0.50); turning on social repulsion spontaneously forms\n")
cat("  unidirectional lanes (lane_order rises above 0.70).\n")

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

snap <- abm_run(corridor, go, ticks = 300, seed = 1, record = "final", progress = FALSE)
ag <- snap$agents
ag$heading <- ifelse(ag$dir > 0, "moving right (+1)", "moving left (-1)")

p <- ggplot(ag, aes(.x, .y, colour = heading)) +
  geom_point(size = 2.6, alpha = 0.9) +
  scale_colour_manual(values = c("#0072B2", "#D55E00")) +
  scale_x_continuous(limits = c(0, 24)) +
  scale_y_continuous(limits = c(0, 6)) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot",
        legend.position = "bottom") +
  labs(title = "Social force pedestrians: spontaneous lane formation at tick 300",
       subtitle = "80 counter-flowing agents in a 24x6 corridor (A = 1.5, B = 0.8)",
       x = "corridor length (x, periodic)", y = "corridor width (y, walls)",
       colour = NULL)
print(p)
ggsave(fig_file("sp-18-helbing-pedestrians.png"), p, width = 8, height = 3.6,
       dpi = 150, bg = "white")
