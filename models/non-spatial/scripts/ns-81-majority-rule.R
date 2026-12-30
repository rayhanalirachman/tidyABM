# 81. Majority Rule in Groups of Three  (Krapivsky & Redner 2003, Physical
#     Review Letters 90(23): 238701)
#
# A well-mixed population splits into random groups of three and everybody in a
# group takes its majority opinion. There are no ties, so neither opinion is
# favoured: the initial majority wins, and the time to consensus grows only with
# the logarithm of the population.
#
# Reported: ticks to consensus from an even start across population size, and
# how often a 45% minority wins.

library(tidyABM)

world <- abm_setup(
  agents  = abm_agents(n = size, op = ~sample(rep(1:0, c(round(n * x0), n - round(n * x0))))),
  globals = list(size = 300L, x0 = 0.5)
)

go <- abm_go(
  abm_match(
    pair = "random", size = 3,
    abm_rules(op ~ as.integer(sum(op) >= 2L))
  )
)

sweep <- abm_run(
  world, go, ticks = 500,
  params   = list(size = c(30L, 120L, 480L, 1920L, 7680L), x0 = c(0.45, 0.5)),
  reps     = 200, seed = 1,
  measures = list(share = ~mean(op)),
  record   = "globals", until = ~mean(op) %in% c(0, 1), progress = FALSE
)

end <- sweep$model[!duplicated(sweep$model[c("size", "x0", ".rep")], fromLast = TRUE), ]
stopifnot(end$share %in% c(0, 1))
tab <- aggregate(cbind(ticks = tick) ~ size, data = end[end$x0 == 0.5, ], FUN = mean)
tab$added <- c(NA, diff(tab$ticks))
tab$minority_wins <- aggregate(share ~ size, data = end[end$x0 == 0.45, ], FUN = mean)$share
tab[2:4] <- round(tab[2:4], 2)
cat("groups of 3, 200 seeds; added = extra ticks for four times the agents\n\n")
print(tab, row.names = FALSE)

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))
p <- ggplot(tab, aes(size, ticks)) +
  geom_line(linewidth = 0.7, colour = "#0072B2") +
  geom_point(size = 2.4, colour = "#0072B2") +
  scale_x_log10() +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot",
        legend.position = "bottom") +
  labs(title = "Majority rule: consensus time grows with the logarithm of the population",
       subtitle = "groups of three, even start, 200 seeds",
       x = "agents (log10)", y = "ticks to consensus")
print(p)
ggsave(fig_file("ns-81-majority-rule.png"), p, width = 7, height = 4.5, dpi = 150, bg = "white")
