library(tidyABM)

# 33. Language Change (Troutman & Wilensky 2007, NetLogo Social Science) -----
# Language users on a preferential-attachment network. Each tick everyone
# utters a form drawn from their own grammar weight and then updates on what
# they heard. Two of the paper's update algorithms are shown.

# the network comes from running the package's preferential-attachment model
pa_network <- function(n, seed = 1) {
  seed_net <- abm_setup(
    agents  = abm_agents(n = 2),
    network = abm_network(type = "manual", edges = data.frame(from = 1, to = 2))
  )
  grow <- abm_go(abm_birth(n = 1, attach = "random_edge"))
  grown <- abm_run(seed_net, grow, ticks = n - 2, seed = seed, record = "final")
  abm_edges(grown)
}

pop <- abm_setup(
  agents  = abm_agents(n = 200, w = ~as.numeric(runif(n) < p_start)),
  network = abm_network(type = "manual", edges = pa_network(200, seed = 1)),
  globals = list(alpha = 0.5, rate = 0.2, p_start = 0.3)
)

go_threshold <- abm_go(
  abm_rules(utterance ~ as.numeric(runif(n()) < w)),   # speak
  abm_neighbours(heard ~ mean(utterance)),             # listen
  abm_rules(w ~ as.numeric(heard >= alpha), when = !is.na(heard))
)

go_reward <- abm_go(
  abm_rules(utterance ~ as.numeric(runif(n()) < w)),   # speak
  abm_neighbours(heard ~ mean(utterance)),             # listen
  abm_rules(w ~ (1 - rate) * w + rate * heard, when = !is.na(heard))
)

run_alg <- function(alg, go) {
  r <- abm_run(pop, go, ticks = 100, seed = 1,
               params   = list(p_start = c(0.2, 0.4, 0.5, 0.6, 0.8)),
               measures = list(mean_w = ~mean(w)),
               record   = "globals")
  do.call(rbind, lapply(c(0.2, 0.4, 0.5, 0.6, 0.8), function(s0) {
    m <- r$model[r$model$p_start == s0, ]
    row <- data.frame(algorithm = alg, target = s0,
                      start = m$mean_w[m$tick == 0], end = m$mean_w[m$tick == 100])
    cat(sprintf("%-9s start %.1f (actual %.2f) -> end %.2f\n",
                alg, s0, row$start, row$end))
    row
  }))
}

sweep <- rbind(run_alg("threshold", go_threshold),
               run_alg("reward",    go_reward))

# --- figure ---------------------------------------------------------------
# Parameter sweep: where the grammar ends up against where it started, for the
# two update algorithms. The threshold rule is a step; the reward rule is not.
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

fig <- ggplot(sweep, aes(start, end, colour = algorithm)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed",
              colour = "grey50") +
  geom_line(linewidth = 0.7) + geom_point() +
  xlim(0, 1) + ylim(0, 1) +
  theme_minimal() +
  labs(title = "Language change: thresholds tip, rewards drift",
       subtitle = "200 speakers on a preferential-attachment network, 100 ticks",
       x = "share using the new form at tick 0",
       y = "share at tick 100", colour = NULL)
print(fig)
ggsave(fig_file("ns-33-language-change.png"), fig, width = 6, height = 4,
       dpi = 120)
