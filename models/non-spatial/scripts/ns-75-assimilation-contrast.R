# 75. Assimilation and Contrast  (Jager & Amblard 2005, Computational &
#     Mathematical Organization Theory 10(4): 295-303)
#
# Social judgement theory as a pair rule on attitudes in [-1, 1]. Closer than u,
# two agents move towards each other (assimilation); further apart than t, they
# move away (contrast); in between nothing happens (non-commitment).
#
# Reported: the spread of attitudes, the share pushed to either end, and the
# number of attitude groups, across the two thresholds.

library(tidyABM)

world <- abm_setup(
  agents  = abm_agents(n = 200L, x = ~runif(n, -1, 1)),
  globals = list(u = 0.4, t = 1.2, mu = 0.1)
)

go <- abm_go(
  abm_match(
    pair = "random",
    abm_rules(x ~ case_when(
      abs(x - partner_x) < u ~ x + mu * (partner_x - x),
      abs(x - partner_x) > t ~ pmin(pmax(x - mu * (partner_x - x), -1), 1),
      .default = x
    ))
  )
)

sweep <- abm_run(
  world, go, ticks = 2000,
  params   = list(u = c(0.2, 0.4, 0.8, 1.2), t = c(1.2, 1.6, 2)),
  reps     = 20, seed = 1,
  measures = list(
    sd     = ~sd(x),
    ends   = ~mean(abs(x) > 0.95),
    groups = ~1 + sum(diff(sort(x)) > 0.1)
  ),
  record = "globals", progress = FALSE
)

end <- sweep$model[sweep$model$tick == 2000, ]
tab <- aggregate(cbind(sd, ends, groups) ~ u + t, data = end, FUN = mean)
tab[3:5] <- round(tab[3:5], 2)
cat("200 agents, mu = 0.1, 2000 ticks, 20 seeds; groups are split by gaps over 0.1\n\n")
print(tab, row.names = FALSE)

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))
runs <- abm_run(world, go, ticks = 400, seed = 1, record = 4, progress = FALSE,
                params = list(u = c(0.4, 1.2), t = c(1.2, 2)))$agents
runs$case <- paste0("assimilate below ", runs$u, ", contrast above ", runs$t)
p <- ggplot(runs, aes(tick, x, group = .id)) +
  geom_line(linewidth = 0.2, alpha = 0.3, colour = "#0072B2") +
  facet_wrap(~case) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot",
        legend.position = "bottom") +
  labs(title = "Assimilation makes one opinion or several, contrast makes two camps",
       subtitle = "200 agents, one line each",
       x = "tick", y = "attitude")
print(p)
ggsave(fig_file("ns-75-assimilation-contrast.png"), p, width = 7, height = 4.5, dpi = 150, bg = "white")
