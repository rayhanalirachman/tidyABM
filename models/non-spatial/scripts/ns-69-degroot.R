# 69. DeGroot Learning  (DeGroot 1974, Journal of the American Statistical
#     Association 69(345): 118-121)
#
# 200 agents hold a belief in [0, 1] and each tick replace it by the plain
# average of their own belief and their neighbours'. On a connected network the
# beliefs meet at one value, sum((d + 1) b0) / sum(d + 1): an agent counts in
# proportion to its degree plus one, not equally.
#
# Reported: the consensus against that exact value, the weight of the best
# connected agent and the ticks needed to agree, on three networks.

library(tidyABM)

world <- abm_setup(
  agents  = abm_agents(n = 200L, belief = ~runif(n), b0 = ~belief,
                       total = 0, deg = 0L),
  network = abm_network(type = net, degree = 4),
  globals = list(net = "scale_free")
)

go <- abm_go(
  abm_neighbours(total ~ sum(belief), deg ~ n(), .default = 0),
  abm_rules(belief ~ (belief + total) / (1 + deg))
)

sweep <- abm_run(
  world, go, ticks = 5000,
  params   = list(net = c("regular", "scale_free", "ring")),
  reps     = 10, seed = 1,
  measures = list(
    spread     = ~max(belief) - min(belief),
    consensus  = ~mean(belief),
    exact      = ~sum((deg + 1) * b0) / sum(deg + 1),
    top_weight = ~max(deg + 1) / sum(deg + 1)
  ),
  record = "globals", until = ~max(belief) - min(belief) < 1e-3,
  progress = FALSE
)

end <- do.call(rbind, by(sweep$model, sweep$model[c("net", ".rep")], function(d) d[nrow(d), ]))
end$error <- abs(end$consensus - end$exact)
tab <- aggregate(cbind(ticks = tick, error, top_weight) ~ net, data = end, FUN = mean)
tab <- tab[order(tab$ticks), ]
tab$error      <- signif(tab$error, 2)
tab$top_weight <- round(tab$top_weight, 3)
cat("200 agents, 10 seeds, run until all beliefs lie within 0.001\n\n")
print(tab, row.names = FALSE)

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

d <- sweep$model[sweep$model$.rep == 1 & sweep$model$tick > 0, ]
p <- ggplot(d, aes(tick, spread, colour = net)) +
  geom_line(linewidth = 0.7) +
  scale_x_log10() + scale_y_log10() +
  scale_colour_manual(values = c("#0072B2", "#D55E00", "#009E73")) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot",
        legend.position = "bottom") +
  labs(title = "DeGroot learning: every network agrees, a ring takes far longer",
       subtitle = "200 agents, one seed per network",
       x = "tick (log10)", y = "largest gap between two beliefs (log10)", colour = NULL)
print(p)
ggsave(fig_file("ns-69-degroot.png"), p, width = 7, height = 4.5, dpi = 150, bg = "white")
