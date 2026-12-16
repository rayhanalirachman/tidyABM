# 67. Galam Majority Rule  (Galam 2002, European Physical Journal B 25(4):
#     403-406)
#
# 400 agents start with initial share p0 holding opinion 1. Each tick the
# population is partitioned into 100 exact groups of size 4 via `sample(grp)`
# and every group adopts its local majority; on a 2-2 tie, opinion 1 wins
# (status-quo / inertia bias).
#
# Reported: probability of total takeover by opinion 1 across p0 in [0.15, 0.40],
# reproducing Galam's exact shifted tipping point p_c = (5 - sqrt(13)) / 6 = 0.2324.

library(tidyABM)

galam <- abm_setup(
  agents  = abm_agents(n = 400L, op = ~as.integer(runif(n) < p0),
                       grp = ~rep(seq_len(100L), each = 4L)),
  globals = list(p0 = 0.25)
)

go <- abm_go(
  abm_rules(grp ~ sample(grp)),
  abm_rules(op ~ as.integer(sum(op) >= 2L), .by = grp)
)

sweep <- abm_run(
  galam, go, ticks = 25,
  params   = list(p0 = c(0.15, 0.20, 0.23, 0.26, 0.30, 0.40)),
  reps     = 40, seed = 1,
  measures = list(share1 = ~mean(op)),
  record   = "globals", progress = FALSE
)

end <- sweep$model[sweep$model$tick == 25, ]
tab <- aggregate(share1 ~ p0, data = end, FUN = mean)
tab$share1 <- round(tab$share1, 3)
cat("400 agents, exact groups of 4 with 2-2 tie going to opinion 1, 40 seeds\n\n")
print(tab, row.names = FALSE)
cat(sprintf("\n  Exact Galam threshold p_c = (5 - sqrt(13)) / 6 = %.4f; a minority\n",
            (5 - sqrt(13)) / 6))
cat("  above 23.2% takes over the entire population.\n")

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

p <- ggplot(tab, aes(p0, share1)) +
  geom_vline(xintercept = (5 - sqrt(13)) / 6, linetype = "dashed", colour = "grey50") +
  geom_line(linewidth = 0.7, colour = "#0072B2") +
  geom_point(size = 2.4, colour = "#0072B2") +
  scale_y_continuous(limits = c(0, 1)) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot") +
  labs(title = "Galam majority rule: minority takeover above p_c = 0.232",
       subtitle = "400 agents, exact size-4 groups, 40 seeds (dashed = exact (5 - sqrt(13))/6)",
       x = "initial share of opinion 1 (p0)", y = "final share of opinion 1")
print(p)
ggsave(fig_file("ns-67-galam-majority.png"), p, width = 7, height = 4.5,
       dpi = 150, bg = "white")
