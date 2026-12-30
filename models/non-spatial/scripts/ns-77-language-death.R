# 77. Language Death  (Abrams & Strogatz 2003, Nature 424: 900)
#
# Two languages compete for speakers. Each tick a speaker of Y switches to X with
# probability rate * x^a * s, and a speaker of X to Y with probability
# rate * (1 - x)^a * (1 - s), where x is the
# share speaking X, s its status and a = 1.31 the value the authors fit to 42
# regions. For a > 1 one language always dies: X wins if it starts above
# x* = 1 / (1 + (s / (1 - s))^(1 / (a - 1))).
#
# Reported: share of runs won by X for starting shares on either side of x*.

library(tidyABM)

world <- abm_setup(
  agents  = abm_agents(n = 1000L, speaks_x = ~seq_len(n) <= round(n * x0)),
  globals = list(s = 0.5, a = 1.31, rate = 0.1, x0 = 0.5, x = ~mean(speaks_x))
)

go <- abm_go(
  abm_rules(speaks_x ~ if_else(speaks_x,
                               runif(n()) >= rate * (1 - x)^a * (1 - s),
                               runif(n()) < rate * x^a * s)),
  abm_global(x ~ mean(speaks_x))
)

sweep <- abm_run(
  world, go, ticks = 3000,
  params = list(s = c(0.40, 0.45, 0.50, 0.55), x0 = seq(0.1, 0.9, 0.1)),
  reps   = 40, seed = 1,
  record = "globals", until = ~x %in% c(0, 1), progress = FALSE
)

end <- sweep$model[!duplicated(sweep$model[c("s", "x0", ".rep")], fromLast = TRUE), ]
wins <- aggregate(x ~ x0 + s, data = end, FUN = function(v) mean(v > 0.5))
wins$tip <- 1 / (1 + (wins$s / (1 - wins$s))^(1 / 0.31))
tab <- do.call(rbind, lapply(split(wins, wins$s), function(d) {
  data.frame(s = d$s[1], tipping_point = round(d$tip[1], 3),
             lost_all_up_to = max(d$x0[d$x == 0]), won_all_from = min(d$x0[d$x == 1]))
}))
cat("1000 speakers, a = 1.31, 40 seeds per cell; starting shares 0.1 to 0.9\n\n")
print(tab, row.names = FALSE)

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))
p <- ggplot(wins, aes(x0, x, colour = factor(s))) +
  geom_vline(aes(xintercept = tip, colour = factor(s)), linetype = "dashed", alpha = 0.6) +
  geom_line(linewidth = 0.7) + geom_point(size = 2) +
  scale_colour_manual(values = c("#0072B2", "#D55E00", "#009E73", "#CC79A7")) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot",
        legend.position = "bottom") +
  labs(title = "Language death: status decides how many speakers are enough",
       subtitle = "1000 speakers, 40 seeds (dashed = tipping point in theory)",
       x = "share speaking X at the start", y = "share of runs won by X",
       colour = "status of X")
print(p)
ggsave(fig_file("ns-77-language-death.png"), p, width = 7, height = 4.5, dpi = 150, bg = "white")
