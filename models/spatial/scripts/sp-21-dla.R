# 21. Diffusion-Limited Aggregation  (Witten & Sander 1981, Physical Review
#     Letters 47(19): 1400-1403)
#
# Random-walk particles diffuse on a 61x61 von Neumann lattice until they touch
# a growing seed cluster at (31, 31) and stick permanently. Tips of branches
# screen the interior from incoming walkers, producing a dendritic fractal
# with Hausdorff dimension D_f ~ 1.71 (well below a compact 2-D disk's 2.0).

library(tidyABM)

dla <- abm_setup(
  agents = list(
    patches = abm_agents(stuck = ~(.x == 31L & .y == 31L), adj = 0L),
    walkers = abm_agents(n = 450L, attached = FALSE)
  ),
  space = abm_space(type = "grid", dims = c(61, 61), diagonals = FALSE,
                    torus = TRUE, on = "patches")
)

go <- abm_go(
  abm_neighbours(adj ~ sum(stuck), .default = 0L),
  abm_move(to = "random_neighbour", who = "walkers", when = !attached),
  abm_tell(stuck ~ TRUE, to = .cell,
           when = .group == "walkers" & !attached & (cell_adj > 0L | cell_stuck)),
  abm_rules(attached ~ TRUE,
            when = .group == "walkers" & !attached & (cell_adj > 0L | cell_stuck))
)

snap <- abm_run(
  dla, go, ticks = 1200, seed = 1,
  measures = list(cluster = ~sum(stuck, na.rm = TRUE)),
  record   = "final", progress = FALSE
)

patches <- snap$agents[snap$agents$.group == "patches" & snap$agents$stuck, ]
r <- sqrt((patches$.x - 31)^2 + (patches$.y - 31)^2)
radii <- c(4, 6, 8, 12, 16, 20)
mass  <- vapply(radii, function(R) sum(r <= R), numeric(1))
fit   <- coef(lm(log(mass) ~ log(radii)))[2]

cat("61x61 von Neumann lattice, 450 walkers, 1200 ticks\n\n")
print(data.frame(radius = radii, mass = mass), row.names = FALSE)
cat(sprintf("\n  cluster size = %d, log-log mass-radius slope D_f = %.2f (2D DLA ~ 1.71)\n",
            nrow(patches), fit))

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

p <- abm_plot_lattice(snap, fill = stuck,
                      colours = c("FALSE" = "#F7F7F7", "TRUE" = "#0072B2")) +
  labs(title = sprintf("Diffusion-Limited Aggregation (N = %d, D_f = %.2f)", nrow(patches), fit),
       subtitle = "61x61 von Neumann lattice, 450 random walkers, 1200 ticks",
       fill = "cluster")
print(p)
ggsave(fig_file("sp-21-dla.png"), p, width = 6.2, height = 5.5,
       dpi = 150, bg = "white")
