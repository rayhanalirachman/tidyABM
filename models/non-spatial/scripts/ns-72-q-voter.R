# 72. Nonlinear q-Voter Model  (Castellano, Munoz & Pastor-Satorras 2009,
#     Physical Review E 80: 041129)
#
# A voter asks q others, drawn with repetition, and changes its mind only if
# all q agree against it; when they are divided it flips with probability eps.
# Here the population is well mixed and everybody updates at once. q = 1 is the
# voter model, where the chance that opinion 1 wins equals its initial share.
#
# Reported: the exit probability across the initial share for q = 1, 2, 3 and
# eps = 0.

library(tidyABM)

world <- abm_setup(
  agents  = abm_agents(n = 100L, op = ~sample(rep(1:0, c(round(n * x0), n - round(n * x0)))),
                       ones = 0L),
  globals = list(q = 2L, eps = 0, x0 = 0.5)
)

go <- abm_go(
  abm_rules(ones ~ rbinom(n(), q, mean(op))),
  abm_rules(op ~ case_when(
    ones == q ~ 1L,
    ones == 0L ~ 0L,
    runif(n()) < eps ~ 1L - op,
    .default = op
  ))
)

sweep <- abm_run(
  world, go, ticks = 3000,
  params   = list(q = 1:3, x0 = c(0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8)),
  reps     = 200, seed = 1,
  measures = list(share = ~mean(op)),
  record   = "globals", until = ~mean(op) %in% c(0, 1), progress = FALSE
)

end <- sweep$model[!duplicated(sweep$model[c("q", "x0", ".rep")], fromLast = TRUE), ]
stopifnot(end$share %in% c(0, 1))
exits <- aggregate(share ~ x0 + q, data = end, FUN = mean)
tab <- reshape(exits, idvar = "x0", timevar = "q", direction = "wide")
names(tab) <- c("x0", "q1", "q2", "q3")
tab[-1] <- round(tab[-1], 3)
cat("100 agents, eps = 0, 200 seeds; share of runs won by opinion 1\n\n")
print(as.data.frame(tab), row.names = FALSE)

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

p <- ggplot(exits, aes(x0, share, colour = factor(q))) +
  geom_abline(linetype = "dashed", colour = "grey50") +
  geom_line(linewidth = 0.7) +
  geom_point(size = 2) +
  scale_colour_manual(values = c("#0072B2", "#D55E00", "#009E73")) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot",
        legend.position = "bottom") +
  labs(title = "q-voter model: asking more people protects the majority",
       subtitle = "100 agents, 200 seeds (dashed = voter model, exit probability = initial share)",
       x = "initial share of opinion 1", y = "chance that opinion 1 wins",
       colour = "people asked (q)")
print(p)
ggsave(fig_file("ns-72-q-voter.png"), p, width = 7, height = 4.5, dpi = 150, bg = "white")
