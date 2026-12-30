# 78. Complex Contagion  (Centola & Macy 2007, American Journal of Sociology
#     113(3): 702-734)
#
# A behaviour spreads on a ring where everybody knows the 4 nearest people on
# each side. A share p of the ties is swapped at random, keeping every degree.
# For a simple contagion one adopting neighbour is enough; for a complex one it
# takes several. It starts from one agent and all of its neighbours.
#
# Reported: ticks until 99% have adopted, and how often that happens, across p,
# for thresholds of 1, 2 and 3 neighbours.

library(tidyABM)

ring_with_swaps <- function(n, k, p, seed) {
  set.seed(seed)
  e <- data.frame(from = rep(seq_len(n), k),
                  to = (rep(seq_len(n), k) + rep(seq_len(k), each = n) - 1) %% n + 1)
  key <- function(a, b) pmin(a, b) * (n + 1) + pmax(a, b)
  for (s in seq_len(round(p * nrow(e) / 2))) {
    repeat {
      i <- sample.int(nrow(e), 2)
      a <- e$from[i[1]]; b <- e$to[i[1]]; c <- e$from[i[2]]; d <- e$to[i[2]]
      new <- key(c(a, c), c(d, b))
      if (a != d && c != b && !any(new %in% key(e$from, e$to))) break
    }
    e$to[i] <- c(d, b)
  }
  e
}

world <- function(p, seed) {
  abm_setup(
    agents  = abm_agents(n = 1000L, adopted = FALSE, seen = 0L),
    network = abm_network(type = "manual", edges = ring_with_swaps(1000, 4, p, seed)),
    globals = list(threshold = 2L, p = p)
  )
}

go <- abm_go(
  abm_rules(adopted ~ TRUE, when = .tick == 1 & .id == 500L),
  abm_neighbours(seen ~ sum(adopted), .default = 0L),
  abm_rules(adopted ~ adopted | seen >= threshold | (.tick == 1 & seen > 0))
)

sweep <- do.call(rbind, lapply(c(0, 0.001, 0.01, 0.03, 0.1, 0.3, 1), function(p) {
  do.call(rbind, lapply(1:10, function(seed) {
    r <- abm_run(world(p, seed), go, ticks = 600, params = list(threshold = 1:3),
                 seed = seed, measures = list(share = ~mean(adopted)),
                 record = "globals", until = ~mean(adopted) >= 0.99,
                 progress = FALSE)$model
    r <- r[!duplicated(r$threshold, fromLast = TRUE), ]
    data.frame(p = p, threshold = r$threshold, done = r$share >= 0.99, ticks = r$tick)
  }))
}))

cell <- aggregate(done ~ threshold + p, data = sweep, FUN = mean)
time <- aggregate(ticks ~ threshold + p, data = sweep[sweep$done, ], FUN = mean)
cell <- merge(cell, time, all.x = TRUE)
tab <- reshape(cell, idvar = "p", timevar = "threshold", direction = "wide")
tab <- round(as.data.frame(tab[order(tab$p), ]), 3)
names(tab) <- c("p", "spread_1", "ticks_1", "spread_2", "ticks_2", "spread_3", "ticks_3")
tab[c(3, 5, 7)] <- round(tab[c(3, 5, 7)], 1)
cat("1000 agents, 8 neighbours, 10 networks; spread = share of runs reaching 99%\n\n")
print(tab, row.names = FALSE)

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))
p <- ggplot(sweep[sweep$done, ], aes(p + 1e-4, ticks, colour = factor(threshold))) +
  stat_summary(fun = mean, geom = "line", linewidth = 0.7) +
  stat_summary(fun = mean, geom = "point", size = 2) +
  scale_x_log10(breaks = c(1e-4, 1e-3, 1e-2, 1e-1, 1), labels = c("0", "0.001", "0.01", "0.1", "1")) +
  scale_y_log10() +
  scale_colour_manual(values = c("#0072B2", "#D55E00", "#009E73", "#CC79A7")) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot",
        legend.position = "bottom") +
  labs(title = "Long ties speed a simple contagion and can stop a complex one",
       subtitle = "1000 agents, 8 neighbours, 10 networks; runs that reach 99% only",
       x = "share of ties swapped at random (p)", y = "ticks to reach 99% (log10)",
       colour = "adopting neighbours needed")
print(p)
ggsave(fig_file("ns-78-complex-contagion.png"), p, width = 7, height = 4.5, dpi = 150, bg = "white")
