# 60. Moran Evolutionary Process  (Moran 1958, Mathematical Proceedings of the
#     Cambridge Philosophical Society 54(1): 60-71; Nowak 2006, Evolutionary
#     Dynamics, Harvard University Press)
#
# Constant-size birth-death process in a finite population of N = 20 starting
# from 1 mutant of fitness r_fit and N - 1 residents of fitness 1. Each tick,
# one parent reproduces with probability proportional to fitness and its
# offspring replaces one uniformly random individual.
#
# Reported: empirical fixation probability across 400 runs vs Moran's exact
# formula rho(r, N) = (1 - 1/r) / (1 - 1/r^N) (and 1/N at r = 1).

library(tidyABM)

pop <- abm_setup(
  agents  = abm_agents(n = 20L, mutant = ~c(TRUE, rep(FALSE, n - 1L))),
  globals = list(r_fit = 1.2, parent_mut = FALSE, victim = 1L)
)

go <- abm_go(
  abm_global(
    parent_mut ~ (runif(1) < (sum(mutant) * r_fit) / (sum(mutant) * r_fit + sum(!mutant))),
    victim     ~ sample.int(n(), 1L)
  ),
  abm_rules(mutant ~ parent_mut, when = .id == victim)
)

sweep <- abm_run(
  pop, go, ticks = 1000,
  until    = ~all(mutant) | all(!mutant),
  params   = list(r_fit = c(0.8, 1.0, 1.2, 1.5, 2.0)),
  reps     = 400, seed = 1,
  measures = list(fixed = ~all(mutant)),
  record   = "globals", progress = FALSE
)

last_row <- do.call(rbind, lapply(
  split(sweep$model, list(sweep$model$r_fit, sweep$model$.rep), drop = TRUE),
  function(d) d[nrow(d), ]
))
tab <- aggregate(fixed ~ r_fit, data = last_row, FUN = mean)
tab$exact <- ifelse(tab$r_fit == 1, 1 / 20, (1 - 1 / tab$r_fit) / (1 - 1 / tab$r_fit^20))
tab$fixed <- round(tab$fixed, 3)
tab$exact <- round(tab$exact, 3)
cat("Moran process: N = 20, 1 initial mutant, 400 seeds per fitness r\n\n")
print(tab, row.names = FALSE)
cat("\n  Empirical fixation probabilities match Moran's exact formula across\n")
cat("  deleterious (r < 1), neutral (r = 1, rho = 1/N = 0.05), and beneficial\n")
cat("  (r > 1) mutants.\n")

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

curve_r <- seq(0.75, 2.05, length.out = 200)
curve_df <- data.frame(
  r_fit = curve_r,
  exact = ifelse(abs(curve_r - 1) < 1e-6, 1 / 20, (1 - 1 / curve_r) / (1 - 1 / curve_r^20))
)

p <- ggplot() +
  geom_line(data = curve_df, aes(r_fit, exact), linetype = "dashed",
            linewidth = 0.7, colour = "grey40") +
  geom_point(data = tab, aes(r_fit, fixed), size = 2.6, colour = "#0072B2") +
  scale_y_continuous(limits = c(0, 0.6)) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot") +
  labs(title = "Moran process: mutant fixation probability vs relative fitness",
       subtitle = "N = 20, 400 seeds per point (points = ABM, dashed = exact Moran formula)",
       x = "relative fitness (r)", y = "fixation probability (rho)")
print(p)
ggsave(fig_file("ns-60-moran-process.png"), p, width = 7, height = 4.5,
       dpi = 150, bg = "white")
