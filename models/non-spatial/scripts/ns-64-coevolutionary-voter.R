# 64. Coevolutionary Voter Model  (Holme & Newman 2006, Physical Review E
#     74(5): 056108)
#
# Adaptive network with 120 agents, mean degree 4, and 10 initial opinions.
# Each tick every agent interacts with a random network neighbour; if their
# opinions disagree, with probability phi the agent rewires the discordant edge
# to a random same-opinion agent, otherwise it adopts its neighbour's opinion.
#
# Reported: surviving opinions and network homophily across rewiring rate phi
# in [0, 0.9] — low phi drives opinion consensus while high phi shatters the
# network into segregated echo-chamber clusters preserving many opinions.

library(tidyABM)

hn <- abm_setup(
  agents  = abm_agents(n = 120L, op = ~sample.int(10L, n, replace = TRUE),
                       u = 0, rewire = FALSE, homophily = 0),
  network = abm_network(type = "poisson", degree = 4),
  globals = list(phi = 0.5)
)

go <- abm_go(
  abm_rules(rewire ~ FALSE, u ~ runif(n())),
  abm_match(
    pair = "network",
    abm_rules(
      rewire ~ (!is.na(partner_op) & op != partner_op & u < phi),
      op     ~ if_else(!is.na(partner_op) & op != partner_op & u >= phi,
                       partner_op, op)
    ),
    abm_unlink(when = rewire)
  ),
  abm_match(
    pair = "one_of", eligible = rewire, among = op == own_op & .id != own_.id,
    abm_link(when = rewire & !is.na(.partner))
  ),
  abm_neighbours(homophily ~ mean(op == own_op), .default = 1)
)

sweep <- abm_run(
  hn, go, ticks = 120,
  params   = list(phi = c(0.0, 0.2, 0.5, 0.8, 0.95)),
  reps     = 5, seed = 1,
  measures = list(
    n_ops     = ~length(unique(op)),
    homophily = ~mean(homophily)
  ),
  record = "globals", progress = FALSE
)

end <- sweep$model[sweep$model$tick == 120, ]
tab <- aggregate(cbind(n_ops, homophily) ~ phi, data = end, FUN = mean)
tab$n_ops     <- round(tab$n_ops, 2)
tab$homophily <- round(tab$homophily, 3)
cat("120 agents, Poisson degree 4, 10 initial opinions, 120 ticks, 5 seeds\n\n")
print(tab, row.names = FALSE)
cat("\n  At low phi the population converges toward consensus; at high phi\n")
cat("  homophilous rewiring freezes many opinions into segregated echo chambers.\n")

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

p <- ggplot(tab, aes(phi, n_ops)) +
  geom_line(linewidth = 0.7, colour = "#0072B2") +
  geom_point(aes(size = homophily), colour = "#0072B2") +
  scale_y_continuous(limits = c(0, 10.5)) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot",
        legend.position = "bottom") +
  labs(title = "Holme-Newman coevolutionary voter model: consensus vs fragmentation",
       subtitle = "120 agents, 10 initial opinions, tick 120, 5 seeds (point size = homophily)",
       x = "rewiring probability (phi)", y = "surviving opinions",
       size = "homophily")
print(p)
ggsave(fig_file("ns-64-coevolutionary-voter.png"), p, width = 7, height = 4.5,
       dpi = 150, bg = "white")
