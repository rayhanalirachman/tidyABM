# 80. Influence Maximisation  (Kempe, Kleinberg & Tardos 2003, Proceedings of
#     the 9th ACM SIGKDD Conference: 137-146)
#
# The independent cascade: an agent that has just become active gets one chance,
# with probability p, to activate each of its neighbours. A campaign can pay a
# few agents to start. The question is whom to pick.
#
# Reported: agents reached from random and from best connected starters on a
# scale-free network, and, as a check, the reach of one starter on a ring, which
# is exactly 1 + 2 p / (1 - p) in a large population.

library(tidyABM)

world <- abm_setup(
  agents  = abm_agents(n = 1000L, active = FALSE, new = FALSE, deg = 0L, fresh = 0L),
  network = abm_network(type = net, degree = 2),
  globals = list(net = "scale_free", pick = "best connected", starters = 10L, p = 0.1)
)

go <- abm_go(
  abm_neighbours(deg ~ n(), fresh ~ sum(new), .default = 0L),
  abm_rules(new ~ if (.tick == 1) {
    rank(if (pick == "random") runif(n()) else -deg + runif(n(), 0, 0.5)) <= starters
  } else {
    !active & runif(n()) < 1 - (1 - p)^fresh
  }),
  abm_rules(active ~ active | new)
)

campaign <- abm_run(
  world, go, ticks = 500,
  params   = list(pick = c("random", "best connected"), starters = c(1L, 5L, 10L, 20L, 40L)),
  reps     = 200, seed = 1,
  measures = list(reached = ~sum(active)),
  record   = "globals", until = ~.tick > 0 & !any(new), progress = FALSE
)
end <- campaign$model[!duplicated(campaign$model[c("pick", "starters", ".rep")], fromLast = TRUE), ]
reach <- aggregate(reached ~ pick + starters, data = end, FUN = mean)
tab <- data.frame(starters = unique(reach$starters),
                  random = reach$reached[reach$pick == "random"],
                  best_connected = reach$reached[reach$pick == "best connected"])
tab$ratio <- round(tab$best_connected / tab$random, 2)
tab[2:3] <- round(tab[2:3], 1)
cat("1000 agents, scale-free network, p = 0.1, 200 seeds; agents reached\n\n")
print(tab, row.names = FALSE)

ring <- abm_run(
  world, go, ticks = 500,
  params   = list(net = "ring", pick = "random", starters = 1L, p = c(0.2, 0.5, 0.8)),
  reps     = 1000, seed = 1,
  measures = list(reached = ~sum(active)),
  record   = "globals", until = ~.tick > 0 & !any(new), progress = FALSE
)$model
ring  <- ring[!duplicated(ring[c("p", ".rep")], fromLast = TRUE), ]
exact <- aggregate(reached ~ p, data = ring, FUN = mean)
cat("\n")
cat(sprintf("  ring, one starter, p = %.1f: reached %.2f, exact %.2f\n",
            exact$p, exact$reached, 1 + 2 * exact$p / (1 - exact$p)), sep = "")

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))
p <- ggplot(reach, aes(starters, reached, colour = pick)) +
  geom_line(linewidth = 0.7) + geom_point(size = 2.2) +
  scale_colour_manual(values = c("#0072B2", "#D55E00", "#009E73", "#CC79A7")) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot",
        legend.position = "bottom") +
  labs(title = "Influence maximisation: a few well connected starters go a long way",
       subtitle = "1000 agents, scale-free network, p = 0.1, 200 seeds",
       x = "starters", y = "agents reached", colour = NULL)
print(p)
ggsave(fig_file("ns-80-influence-maximisation.png"), p, width = 7, height = 4.5, dpi = 150, bg = "white")
