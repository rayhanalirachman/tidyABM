# 59. Kuramoto Coupled Oscillators  (Kuramoto 1975, Lecture Notes in Physics
#     39: 420-422; Strogatz 2000, Physica D 143: 1-20)
#
# All-to-all coupled phase oscillators with Gaussian natural frequencies
# omega_i ~ N(0, 1):
#   d theta_i / dt = omega_i + K * R * sin(psi - theta_i)
# where R * exp(i * psi) = mean(exp(i * theta)) is the complex order parameter.
#
# Reported: steady-state coherence R across coupling K in [0.5, 3.5],
# reproducing the synchronization phase transition at the exact mean-field
# threshold K_c = sqrt(8 / pi) = 1.596.

library(tidyABM)

osc <- abm_setup(
  agents  = abm_agents(n = 500L, theta = ~runif(n, -pi, pi), omega = ~rnorm(n, 0, 1)),
  globals = list(K = 2.0, step_dt = 0.05, cx = 0, cy = 0, R = 0, psi = 0)
)

go <- abm_go(
  abm_global(
    cx  ~ mean(cos(theta)),
    cy  ~ mean(sin(theta)),
    R   ~ sqrt(cx^2 + cy^2),
    psi ~ atan2(cy, cx)
  ),
  abm_rules(theta ~ theta + step_dt * (omega + K * R * sin(psi - theta)))
)

sweep <- abm_run(
  osc, go, ticks = 400,
  params   = list(K = c(0.5, 1.0, 1.5, 1.8, 2.2, 2.8, 3.5)),
  reps     = 3, seed = 1,
  measures = list(coherence = ~sqrt(mean(cos(theta))^2 + mean(sin(theta))^2)),
  record   = "globals", progress = FALSE
)

late <- sweep$model[sweep$model$tick > 300, ]
tab <- aggregate(coherence ~ K, data = late, FUN = mean)
tab$coherence <- round(tab$coherence, 3)
cat("500 oscillators, omega ~ N(0, 1), K_c = sqrt(8/pi) = 1.596, 3 seeds\n\n")
print(tab, row.names = FALSE)
cat("\n  Coherence R stays near 0 (1/sqrt(N) ~ 0.045) below K_c = 1.596 and\n")
cat("  rises continuously toward 1 above K_c.\n")

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

p <- ggplot(tab, aes(K, coherence)) +
  geom_vline(xintercept = sqrt(8 / pi), linetype = "dashed", colour = "grey50") +
  geom_line(linewidth = 0.7, colour = "#0072B2") +
  geom_point(size = 2.2, colour = "#0072B2") +
  scale_y_continuous(limits = c(0, 1)) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot") +
  labs(title = "Kuramoto model: synchronization transition at K_c = sqrt(8/pi)",
       subtitle = "500 oscillators, omega ~ N(0, 1), 3 seeds (dashed = exact K_c = 1.596)",
       x = "coupling strength (K)", y = "phase coherence (R)")
print(p)
ggsave(fig_file("ns-59-kuramoto.png"), p, width = 7, height = 4.5,
       dpi = 150, bg = "white")
