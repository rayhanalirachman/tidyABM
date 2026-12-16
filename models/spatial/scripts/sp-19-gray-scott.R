# 19. Gray-Scott Reaction-Diffusion  (Gray & Scott 1984, Chemical Engineering
#     Science 39(6): 1087-1097; Pearson 1993, Science 261: 189-192)
#
# Two-species chemical reaction-diffusion on a 50x50 von Neumann torus:
#   du/dt = Du * laplacian(u) - u * v^2 + F * (1 - u)
#   dv/dt = Dv * laplacian(v) + u * v^2 - (F + k) * v
#
# Reported: pattern formation across kill rates k at fixed feed rate F = 0.037,
# showing the window where spatial heterogeneity (sd(v) > 0.08) persists as
# self-replicating spots and stripes rather than collapsing to uniform v = 0.

library(tidyABM)

gs <- abm_setup(
  agents = abm_agents(
    u     = ~if_else(.x >= 22L & .x <= 28L & .y >= 22L & .y <= 28L, 0.50, 1.0),
    v     = ~if_else(.x >= 22L & .x <= 28L & .y >= 22L & .y <= 28L, 0.25 + runif(n, 0, 0.05), 0.0),
    u_bar = 1.0, v_bar = 0.0
  ),
  space   = abm_space(type = "grid", dims = c(50, 50), diagonals = FALSE, torus = TRUE),
  globals = list(Du = 0.20, Dv = 0.10, F_rate = 0.037, k_rate = 0.060)
)

go <- abm_go(
  abm_neighbours(u_bar ~ mean(u), v_bar ~ mean(v)),
  abm_rules(
    u ~ pmin(1, pmax(0, u + Du * 4 * (u_bar - u) - u * v * v + F_rate * (1 - u))),
    v ~ pmin(1, pmax(0, v + Dv * 4 * (v_bar - v) + u * v * v - (F_rate + k_rate) * v))
  )
)

sweep <- abm_run(
  gs, go, ticks = 1500,
  params   = list(k_rate = c(0.052, 0.060, 0.064, 0.070)),
  seed     = 1,
  measures = list(mean_v = ~mean(v), sd_v = ~sd(v), max_v = ~max(v)),
  record   = "globals", progress = FALSE
)

end <- sweep$model[sweep$model$tick == 1500, c("k_rate", "mean_v", "sd_v", "max_v")]
end$mean_v <- round(end$mean_v, 3)
end$sd_v   <- round(end$sd_v, 3)
end$max_v  <- round(end$max_v, 3)
cat("50x50 von Neumann torus, Du = 0.20, Dv = 0.10, F = 0.037, tick 1500\n\n")
print(end, row.names = FALSE)
cat("\n  Patterns form in a narrow (F, k) band (k ~ 0.060-0.064): too low fills\n")
cat("  or destabilises, too high (k = 0.070) extinguishes v everywhere.\n")

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

snap <- abm_run(gs, go, ticks = 1500, seed = 1, record = "final", progress = FALSE)
p <- abm_plot_lattice(snap, fill = v) +
  scale_fill_viridis_c(option = "magma", limits = c(0, 0.4)) +
  labs(title = "Gray-Scott reaction-diffusion at tick 1500 (50x50 torus)",
       subtitle = "Du = 0.20, Dv = 0.10, F = 0.037, k = 0.060 (Turing spots/stripes)",
       fill = "v")
print(p)
ggsave(fig_file("sp-19-gray-scott.png"), p, width = 6.2, height = 5.5,
       dpi = 150, bg = "white")
