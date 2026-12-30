# 74. CODA: Continuous Opinions, Discrete Actions  (Martins 2008, International
#     Journal of Modern Physics C 19(4): 617-624)
#
# An agent holds a probability that A is the better choice, but shows others
# only the choice itself. It reads each choice it sees as evidence that is right
# with probability alpha, so by Bayes' rule its log-odds move one fixed step
# towards the choice observed. Beliefs are kept here in those steps.
#
# Reported: on a ring, a random regular network and a well-mixed population, the
# share holding the minority choice, how many steps an agent stands from
# changing its mind, and the share that is more than 99.9% certain.

library(tidyABM)

world <- abm_setup(
  agents  = abm_agents(n = 400L, steps = ~runif(n, -1, 1)),
  network = abm_network(type = net, degree = k),
  globals = list(net = "ring", k = 4, alpha = 0.7)
)

go <- abm_go(
  abm_match(
    pair = "network",
    abm_rules(steps ~ steps + sign(partner_steps))
  )
)

sweep <- abm_run(
  world, go, ticks = 500,
  params   = list(net = c("ring", "regular"), k = c(4, 100)),
  reps     = 20, seed = 1,
  measures = list(
    minority = ~min(mean(steps > 0), mean(steps < 0)),
    distance = ~mean(abs(steps)),
    certain  = ~mean(plogis(abs(steps) * log(alpha / (1 - alpha))) > 0.999)
  ),
  record = "globals", progress = FALSE
)

end <- sweep$model[sweep$model$tick == 500, ]
tab <- aggregate(cbind(minority, distance, certain) ~ net + k, data = end, FUN = mean)
tab[3:5] <- round(tab[3:5], 3)
cat("400 agents, alpha = 0.7, 500 ticks, 20 seeds; k = neighbours per agent\n\n")
print(tab, row.names = FALSE)

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))
p <- ggplot(transform(sweep$model, k = paste(k, "neighbours")),
            aes(tick, minority, colour = net, group = interaction(net, .rep))) +
  geom_line(linewidth = 0.4, alpha = 0.6) +
  facet_wrap(~k) +
  scale_colour_manual(values = c("#0072B2", "#D55E00", "#009E73", "#CC79A7")) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot",
        legend.position = "bottom") +
  labs(title = "CODA: local contact freezes the minority in place",
       subtitle = "400 agents, one line per seed",
       x = "tick", y = "share holding the minority choice", colour = NULL)
print(p)
ggsave(fig_file("ns-74-coda.png"), p, width = 7, height = 4.5, dpi = 150, bg = "white")
