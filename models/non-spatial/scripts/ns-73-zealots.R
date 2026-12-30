# 73. Voter Model with Zealots  (Mobilia, Petersen & Redner 2007, Journal of
#     Statistical Mechanics: P08029)
#
# A well-mixed voter model in which z1 agents always say 1 and z0 always say 0.
# Each tick one agent, if it is free, copies a random other agent. A handful of
# zealots is enough to stop consensus for good, and the share of opinion 1 among
# the free agents settles on a Beta(z1, z0) distribution whatever their number.
#
# Reported: mean and standard deviation of that share against the Beta values.

library(tidyABM)

world <- abm_setup(
  agents  = abm_agents(n = 200L, zealot = ~seq_len(n) <= z1 + z0,
                       op = ~if_else(zealot, as.integer(seq_len(n) <= z1),
                                     sample(0:1, n, replace = TRUE))),
  globals = list(z1 = 4L, z0 = 4L, chosen = 0L, model = 0L)
)

go <- abm_go(
  abm_global(chosen ~ sample.int(n(), 1L), model ~ sample.int(n() - 1L, 1L)),
  abm_global(model ~ op[model + (model >= chosen)]),
  abm_rules(op ~ model, when = .id == chosen & !zealot)
)

sweep <- abm_run(
  world, go, ticks = 200000,
  params   = list(z1 = c(1L, 4L, 16L), z0 = c(4L, 16L)),
  reps     = 10, seed = 1,
  measures = list(free1 = ~mean(op[!zealot])),
  record   = "globals", progress = FALSE
)

d <- sweep$model[sweep$model$tick > 20000 & sweep$model$tick %% 200 == 0, ]
tab <- aggregate(free1 ~ z1 + z0, data = d, FUN = function(v) c(mean(v), sd(v)))
tab <- data.frame(z1 = tab$z1, z0 = tab$z0, mean = tab$free1[, 1], sd = tab$free1[, 2])
tab$beta_mean <- tab$z1 / (tab$z1 + tab$z0)
tab$beta_sd   <- sqrt(tab$z1 * tab$z0 / ((tab$z1 + tab$z0)^2 * (tab$z1 + tab$z0 + 1)))
tab[3:6] <- round(tab[3:6], 3)
cat("200 agents, 200,000 single updates, first 10% dropped, 10 seeds\n\n")
print(tab, row.names = FALSE)

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

s <- d[d$z0 == 4, ]
curve <- do.call(rbind, lapply(unique(s$z1), function(z) {
  data.frame(z1 = z, x = seq(0.005, 0.995, 0.005), f = dbeta(seq(0.005, 0.995, 0.005), z, 4))
}))
p <- ggplot(s, aes(free1)) +
  geom_histogram(aes(y = after_stat(density)), binwidth = 0.05, boundary = 0, fill = "grey80") +
  geom_line(data = curve, aes(x, f), colour = "#0072B2", linewidth = 0.7) +
  facet_wrap(~z1, labeller = labeller(z1 = function(v) paste("zealots for 1:", v))) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot") +
  labs(title = "Zealots in the voter model: a few keep the argument open for ever",
       subtitle = "200 agents, 4 zealots for 0 (line = Beta distribution)",
       x = "share of opinion 1 among free agents", y = "density")
print(p)
ggsave(fig_file("ns-73-zealots.png"), p, width = 7, height = 4.5, dpi = 150, bg = "white")
