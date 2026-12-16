# 20. Bak-Tang-Wiesenfeld Sandpile  (Bak, Tang & Wiesenfeld 1987,
#     Physical Review Letters 59(4): 381-384)
#
# Abelian sandpile on a 25x25 open von Neumann lattice (torus = FALSE, grains
# toppling off the boundary are lost). Whenever the pile is stable, one grain
# is dropped on a random cell; whenever any cell reaches z >= 4, all unstable
# cells topple simultaneously (z -> z - 4) and pass 1 grain to each neighbour.
#
# Reported: convergence to the self-organized critical mean height z_c ~ 2.1
# and the heavy-tailed power-law distribution of avalanche sizes.

library(tidyABM)

pile <- abm_setup(
  agents  = abm_agents(z = ~sample(0:3, n, replace = TRUE), inflow = 0L),
  space   = abm_space(type = "grid", dims = c(25, 25), diagonals = FALSE, torus = FALSE),
  globals = list(drop_id = 0L, av_size = 0L)
)

go <- abm_go(
  abm_global(drop_id ~ sample.int(n(), 1L), av_size ~ 0L),
  abm_rules(z ~ z + 1L, when = .id == drop_id),
  abm_repeat(
    abm_global(av_size ~ av_size + sum(z >= 4L)),
    abm_neighbours(inflow ~ sum(z >= 4L), .default = 0L),
    abm_rules(z ~ if_else(z >= 4L, z - 4L, z) + inflow),
    until = all(z < 4L),
    max = 500L
  )
)

res <- abm_run(
  pile, go, ticks = 1000, seed = 1,
  measures = list(mean_z = ~mean(z)),
  record   = "globals", progress = FALSE
)

df <- res$model[res$model$tick > 300, ]
sizes <- df$av_size[df$av_size > 0L]

cat("25x25 open von Neumann sandpile, ticks 301-1000 (1 grain drop + full avalanche per tick)\n\n")
cat(sprintf("  mean height z_c   : %.3f  (2D BTW thermodynamic limit ~ 2.125)\n", mean(df$mean_z)))
cat(sprintf("  avalanches        : %d\n", length(sizes)))
cat(sprintf("  median / 90%% / max: %.0f / %.0f / %.0f topplings\n",
            median(sizes), quantile(sizes, 0.9), max(sizes)))

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

breaks <- c(1, 2, 4, 8, 16, 32, 64, 128, 256, 512, 1024, 4096)
bins <- cut(as.numeric(sizes), breaks = breaks, right = FALSE)
counts <- as.numeric(table(bins))
mids <- sqrt(breaks[-length(breaks)] * breaks[-1])
widths <- diff(breaks)
ccdf <- data.frame(size = mids, density = counts / (sum(counts) * widths))
ccdf <- ccdf[ccdf$density > 0, ]

p <- ggplot(ccdf, aes(size, density)) +
  geom_point(size = 2.2, colour = "#0072B2") +
  geom_line(linewidth = 0.6, colour = "#0072B2") +
  scale_x_log10() +
  scale_y_log10() +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot") +
  labs(title = "Bak-Tang-Wiesenfeld sandpile: power-law avalanche sizes",
       subtitle = sprintf("25x25 open lattice, %d avalanches, mean height z_c = %.3f",
                          length(sizes), mean(df$mean_z)),
       x = "avalanche size s (total topplings, log10)",
       y = "probability density P(s) (log10)")
print(p)
ggsave(fig_file("sp-20-sandpile.png"), p, width = 7, height = 4.5,
       dpi = 150, bg = "white")
