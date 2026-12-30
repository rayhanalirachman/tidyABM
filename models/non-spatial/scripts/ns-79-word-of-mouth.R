# 79. Talk of the Network: Word of Mouth  (Goldenberg, Libai & Muller 2001,
#     Marketing Letters 12(3): 211-223)
#
# Consumers live in personal networks of 20 with strong ties, and each period
# also run into a few random people, their weak ties. An uninformed consumer
# hears of the product from an advert with probability ad, from each informed
# strong tie with probability strong and from each informed weak tie with
# probability weak: p = 1 - (1 - ad)(1 - weak)^m (1 - strong)^j.
#
# Reported: periods until 16%, 50% and 95% know, with and without weak ties.

library(tidyABM)

world <- abm_setup(
  agents  = abm_agents(n = 3000L, informed = FALSE, circle = ~rep(1:(n / 20), each = 20),
                       j = 0L, m = 0L),
  globals = list(ad = 0.005, strong = 0.04, weak = 0.01, met = 15L)
)

go <- abm_go(
  abm_rules(m ~ rbinom(n(), met, mean(informed))),
  abm_rules(j ~ sum(informed), .by = circle),
  abm_rules(informed ~ runif(n()) < 1 - (1 - ad) * (1 - weak)^m * (1 - strong)^j,
            when = !informed)
)

sweep <- abm_run(
  world, go, ticks = 300,
  params   = list(met = c(0L, 5L, 15L, 30L), ad = c(0.0005, 0.005)),
  reps     = 20, seed = 1,
  measures = list(share = ~mean(informed)),
  record   = "globals", until = ~mean(informed) >= 0.95, progress = FALSE
)

reach <- function(level) {
  aggregate(tick ~ met + ad, data = sweep$model[sweep$model$share >= level, ][
    !duplicated(sweep$model[sweep$model$share >= level, c("met", "ad", ".rep")]), ], FUN = mean)
}
tab <- cbind(reach(0.16), t50 = reach(0.5)$tick, t95 = reach(0.95)$tick)
names(tab)[3] <- "t16"
tab[3:5] <- round(tab[3:5], 1)
cat("3000 consumers in circles of 20, strong = 0.04, weak = 0.01, 20 seeds\n")
cat("met = random people met per period; t16 = period in which 16% know\n\n")
print(tab, row.names = FALSE)

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))
d <- aggregate(share ~ tick + met + ad, data = sweep$model, FUN = mean)
p <- ggplot(d, aes(tick, share, colour = factor(met))) +
  geom_line(linewidth = 0.7) +
  facet_wrap(~ad, scales = "free_x", labeller = labeller(ad = function(v) paste("advertising:", v))) +
  scale_colour_manual(values = c("#0072B2", "#D55E00", "#009E73", "#CC79A7")) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot",
        legend.position = "bottom") +
  labs(title = "Word of mouth: weak ties carry news between circles",
       subtitle = "3000 consumers in circles of 20, mean of 20 seeds",
       x = "period", y = "share informed", colour = "random people met per period")
print(p)
ggsave(fig_file("ns-79-word-of-mouth.png"), p, width = 7, height = 4.5, dpi = 150, bg = "white")
