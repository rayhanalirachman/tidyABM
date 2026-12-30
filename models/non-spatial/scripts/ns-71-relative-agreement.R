# 71. Relative Agreement and Extremism  (Deffuant, Amblard, Weisbuch & Faure
#     2002, Journal of Artificial Societies and Social Simulation 5(4): 1)
#
# Opinions lie in [-1, 1] and each comes with an uncertainty. When two agents
# meet, the overlap of their opinion segments, relative to the speaker's
# uncertainty, decides how far the listener moves in opinion and uncertainty.
# A share pe of the agents, half at each end, are extremists: they are certain
# (ue = 0.1). Everybody else starts with uncertainty U.
#
# Reported: where the moderates end up across U, with the paper's indicator
# y = p_plus^2 + p_minus^2 (0 = centre, 0.5 = both extremes, 1 = one extreme).

library(tidyABM)

world <- abm_setup(
  agents  = abm_agents(
    n = 200L, x = ~runif(n, -1, 1),
    extremist = ~rank(x) <= n * pe / 2 | rank(x) > n * (1 - pe / 2),
    u = ~if_else(extremist, ue, U), h = 0
  ),
  globals = list(U = 0.4, pe = 0.2, ue = 0.1, mu = 0.5)
)

go <- abm_go(
  abm_match(
    pair = "random",
    abm_rules(h ~ pmin(x + u, partner_x + partner_u) - pmax(x - u, partner_x - partner_u)),
    abm_rules(
      x ~ x + mu * (h / partner_u - 1) * (partner_x - x),
      u ~ u + mu * (h / partner_u - 1) * (partner_u - u),
      when = h > partner_u
    )
  )
)

sweep <- abm_run(
  world, go, ticks = 400,
  params   = list(U = c(0.2, 0.4, 0.8, 1.2, 1.4, 2.0), pe = c(0.05, 0.1, 0.2)),
  reps     = 40, seed = 1,
  measures = list(p_plus  = ~mean(x[!extremist] > 0.7),
                  p_minus = ~mean(x[!extremist] < -0.7)),
  record = "globals", progress = FALSE
)

end <- sweep$model[sweep$model$tick == 400, ]
end$extreme <- end$p_plus + end$p_minus
end$y       <- end$p_plus^2 + end$p_minus^2
end$single  <- end$y > 0.8
tab <- aggregate(cbind(extreme, y, single) ~ U + pe, data = end, FUN = mean)
tab[3:5] <- round(tab[3:5], 3)
cat("200 agents, mu = 0.5, ue = 0.1, 400 ticks, 40 seeds\n")
cat("extreme = share of moderates that end beyond 0.7; single = runs with y > 0.8\n\n")
print(tab, row.names = FALSE)

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

p <- ggplot(end, aes(factor(U), y)) +
  geom_jitter(width = 0.15, height = 0, alpha = 0.5, size = 1.4, colour = "#0072B2") +
  facet_wrap(~pe, labeller = labeller(pe = function(v) paste("extremists:", v))) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot") +
  labs(title = "Relative agreement: uncertain moderates are captured by the extremes",
       subtitle = "one point per seed; y = 0 centre, 0.5 both extremes, 1 a single extreme",
       x = "initial uncertainty of the moderates (U)", y = "indicator y")
print(p)
ggsave(fig_file("ns-71-relative-agreement.png"), p, width = 7, height = 4.5, dpi = 150, bg = "white")
