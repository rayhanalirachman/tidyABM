# 17. Boids Flocking  (Reynolds 1987, Computer Graphics 21(4): 25-34)
#
# Three-rule steering on a 2-D continuous torus: separation (repel neighbours
# within r_sep), alignment (match velocity of neighbours within r_align), and
# cohesion (steer toward the centre of mass of neighbours within r_align).
#
# Reported: polarisation phi and crowding fraction (share of boids with a
# neighbour inside r_sep) as alignment and separation weights are turned on.

library(tidyABM)

boids <- abm_setup(
  agents = abm_agents(
    n  = 150L,
    vx = ~runif(n, -1, 1),
    vy = ~runif(n, -1, 1),
    ax = 0, ay = 0,
    cx = 0, cy = 0,
    sx = 0, sy = 0
  ),
  space   = abm_space(type = "continuous", dims = c(20, 20), torus = TRUE),
  globals = list(r_align = 3.5, r_sep = 1.0,
                 w_align = 0.5, w_coh = 0.05, w_sep = 0.8, speed = 0.4)
)

go <- abm_go(
  abm_neighbours(
    ax ~ mean(vx), ay ~ mean(vy), cx ~ mean(.dx), cy ~ mean(.dy),
    within = .id != own_.id & .dist <= r_align, .default = 0
  ),
  abm_neighbours(
    sx ~ sum(-.dx), sy ~ sum(-.dy),
    within = .id != own_.id & .dist <= r_sep, .default = 0
  ),
  abm_rules(
    vx ~ vx + w_align * ax + w_coh * cx + w_sep * sx,
    vy ~ vy + w_align * ay + w_coh * cy + w_sep * sy
  ),
  abm_rules(
    vx ~ speed * vx / pmax(sqrt(vx^2 + vy^2), 1e-8),
    vy ~ speed * vy / pmax(sqrt(vx^2 + vy^2), 1e-8)
  ),
  abm_move(to = offset(vx, vy))
)

sweep <- abm_run(
  boids, go, ticks = 250,
  params   = list(w_align = c(0.0, 0.2, 0.5), w_sep = c(0.0, 0.8)),
  reps     = 3, seed = 1,
  measures = list(
    phi     = ~sqrt(mean(vx)^2 + mean(vy)^2) / speed,
    crowded = ~mean(sx != 0 | sy != 0)
  ),
  record = "globals", progress = FALSE
)

late <- sweep$model[sweep$model$tick > 200, ]
tab <- aggregate(cbind(phi, crowded) ~ w_align + w_sep, data = late, FUN = mean)
tab$phi     <- round(tab$phi, 3)
tab$crowded <- round(tab$crowded, 3)
cat("150 boids on a 20x20 torus, r_align = 3.5, r_sep = 1.0, 250 ticks, 3 seeds\n\n")
print(tab, row.names = FALSE)
cat("\n  Alignment drives collective polarisation phi toward 1; separation cuts\n")
cat("  near-neighbour crowding without breaking flock alignment.\n")

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

tab$sep_label <- ifelse(tab$w_sep == 0, "no separation (w_sep = 0)",
                        "with separation (w_sep = 0.8)")
p <- ggplot(tab, aes(w_align, phi, colour = sep_label)) +
  geom_line(linewidth = 0.7) +
  geom_point(aes(size = crowded)) +
  scale_colour_manual(values = c("#D55E00", "#0072B2")) +
  scale_y_continuous(limits = c(0, 1)) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot",
        legend.position = "bottom") +
  labs(title = "Reynolds Boids: alignment vs separation on a 20x20 torus",
       subtitle = "150 boids, r_align = 3.5, r_sep = 1.0, ticks 201-250 (point size = crowded share)",
       x = "alignment weight (w_align)", y = "polarisation (phi)",
       colour = NULL, size = "crowded")
print(p)
ggsave(fig_file("sp-17-boids.png"), p, width = 7.5, height = 4.5,
       dpi = 150, bg = "white")
