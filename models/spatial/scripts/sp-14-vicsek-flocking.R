# 14. Vicsek Flocking  (Vicsek, Czirók, Ben-Jacob, Cohen & Shochet 1995,
#     Physical Review Letters 75(6): 1226-1229)
#
# Self-propelled particles on a 2-D continuous torus. Each tick every particle
# adopts the average heading of all particles within radius `r` (itself
# included) plus uniform angular noise in [-eta/2, eta/2], then steps forward
# at constant speed `v`.
#
# Reported: the Vicsek polarisation order parameter phi = |mean(exp(i*theta))|
# across the noise transition from ordered flocking (eta -> 0) to disordered
# motion (eta -> 2*pi).

library(tidyABM)

flock <- abm_setup(
  agents = abm_agents(
    n     = 300L,
    theta = ~runif(n, -pi, pi),
    sx    = 0,
    sy    = 0
  ),
  space   = abm_space(type = "continuous", dims = c(20, 20), torus = TRUE),
  globals = list(r = 1.5, v = 0.3, eta = 0.5)
)

go <- abm_go(
  abm_neighbours(sx ~ sum(cos(theta)), sy ~ sum(sin(theta)),
                 within = .dist <= r, .default = 0),
  abm_rules(theta ~ atan2(sy + sin(theta), sx + cos(theta)) +
              runif(n(), -eta / 2, eta / 2)),
  abm_move(to = offset(v * cos(theta), v * sin(theta)))
)

sweep <- abm_run(
  flock, go, ticks = 200,
  params   = list(eta = c(0.1, 0.5, 1.0, 2.0, 3.0, 4.5)), reps = 3, seed = 1,
  measures = list(phi = ~sqrt(mean(cos(theta))^2 + mean(sin(theta))^2)),
  record   = "globals", progress = FALSE
)

cat("300 particles on a 20x20 continuous torus, r = 1.5, v = 0.3, 200 ticks, 3 seeds\n\n")
etas <- sort(unique(sweep$model$eta))
late <- sweep$model[sweep$model$tick > 150, ]
tab <- data.frame(
  eta = etas,
  phi = round(vapply(etas, function(e) mean(late$phi[late$eta == e]), numeric(1)), 3)
)
print(tab, row.names = FALSE)
cat("\n  phi = |mean(exp(i * theta))| is 1 when all particles fly together and\n")
cat("  near 0 when headings are disordered; increasing noise eta drives a\n")
cat("  continuous order-disorder transition.\n")

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

p <- ggplot(tab, aes(eta, phi)) +
  geom_line(linewidth = 0.7, colour = "#0072B2") +
  geom_point(size = 2, colour = "#0072B2") +
  scale_y_continuous(limits = c(0, 1)) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot") +
  labs(title = "Vicsek flocking: order-disorder transition with angular noise",
       subtitle = "300 particles on a 20x20 continuous torus, r = 1.5, v = 0.3, 3 seeds",
       x = "noise amplitude (eta)", y = "polarisation order parameter (phi)")
print(p)
ggsave(fig_file("sp-14-vicsek-flocking.png"), p, width = 7, height = 4.5,
       dpi = 150, bg = "white")
