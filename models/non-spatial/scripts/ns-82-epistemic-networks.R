# 82. The Communication Structure of Epistemic Communities  (Zollman 2007,
#     Philosophy of Science 74(5): 574-587)
#
# Scientists choose between an old method that works half of the time and a new
# one that works a little better, which they do not know. Each holds a Beta
# belief about the new method. Those who think it better try it 1000 times, and
# everybody updates on their own results and on their neighbours'. If all doubt
# it, nobody tries it again and the truth is lost.
#
# Reported: how often the community settles on the better method and how fast,
# across the number of colleagues each scientist listens to.

library(tidyABM)

world <- abm_setup(
  agents  = abm_agents(n = 9L, a = ~runif(n, 0, 4), b = ~runif(n, 0, 4),
                       tries = 0, wins = 0, seen_tries = 0, seen_wins = 0),
  network = abm_network(type = "ring", degree = k),
  globals = list(k = 2, edge = 0.001, trials = 1000)
)

go <- abm_go(
  abm_rules(tries ~ if_else(a / (a + b) > 0.5, trials, 0)),
  abm_rules(wins ~ rbinom(n(), tries, 0.5 + edge)),
  abm_neighbours(seen_tries ~ sum(tries), seen_wins ~ sum(wins)),
  abm_rules(a ~ a + wins + seen_wins,
            b ~ b + tries - wins + seen_tries - seen_wins)
)

sweep <- abm_run(
  world, go, ticks = 3000,
  params   = list(k = c(2, 4, 8)),
  reps     = 1000, seed = 1,
  measures = list(using = ~mean(a / (a + b) > 0.5)),
  record   = "globals", until = ~!any(a / (a + b) > 0.5), progress = FALSE
)

m   <- sweep$model
end <- m[!duplicated(m[c("k", ".rep")], fromLast = TRUE), ]
last_doubt <- aggregate(tick ~ k + .rep, data = m[m$using < 1, ], FUN = max)
end <- merge(end[c("k", ".rep", "using")], last_doubt)
tab <- data.frame(
  neighbours   = sort(unique(end$k)),
  found_truth  = round(tapply(end$using == 1, end$k, mean), 3),
  gave_up      = round(tapply(end$using == 0, end$k, mean), 3),
  median_ticks = tapply(ifelse(end$using == 1, end$tick, NA), end$k, median, na.rm = TRUE)
)
cat("9 scientists on a ring, new method 0.501 against 0.5, 1000 seeds, 3000 ticks\n\n")
print(tab, row.names = FALSE)

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))
p <- ggplot(tab, aes(median_ticks, found_truth, label = paste(neighbours, "neighbours"))) +
  geom_line(linewidth = 0.7, colour = "grey70") +
  geom_point(size = 2.6, colour = "#0072B2") +
  geom_text(vjust = -1, size = 3.4) +
  scale_x_continuous(expand = expansion(mult = 0.15)) +
  scale_y_continuous(expand = expansion(mult = 0.2)) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot",
        legend.position = "bottom") +
  labs(title = "Scientists who talk less take longer and are right more often",
       subtitle = "9 scientists, 1000 seeds",
       x = "ticks until all use the better method (median)", y = "share of runs that find it")
print(p)
ggsave(fig_file("ns-82-epistemic-networks.png"), p, width = 7, height = 4.5, dpi = 150, bg = "white")
