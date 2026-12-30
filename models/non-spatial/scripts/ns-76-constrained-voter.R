# 76. Three-State Constrained Voter  (Vazquez, Krapivsky & Redner 2003, Journal
#     of Physics A 36(3): L61-L68)
#
# Leftists (-1), centrists (0) and rightists (1) meet in random pairs. When a
# centrist meets an extremist, one of the two, at random, takes the other's
# opinion; a leftist and a rightist do not talk. The population ends in
# consensus or in a frozen mix of left and right. Seen as centrists against
# everybody else it is a voter model, so all turn centrist with a probability
# equal to the initial share of centrists.
#
# Reported: how runs end, across the initial share of centrists.

library(tidyABM)

world <- abm_setup(
  agents  = abm_agents(n = 100L, op = ~sample(rep(c(0, -1, 1),
              c(n - 2 * round(n * (1 - z) / 2), rep(round(n * (1 - z) / 2), 2))))),
  globals = list(z = 0.5)
)

go <- abm_go(
  abm_match(
    pair = "random",
    abm_rules(op ~ if_else(op * partner_op == -1, op, rep(op[sample.int(2L, 1L)], n())))
  )
)

sweep <- abm_run(
  world, go, ticks = 5000,
  params   = list(z = c(0.2, 0.4, 0.6, 0.8)),
  reps     = 400, seed = 1,
  measures = list(centre = ~mean(op == 0), left = ~mean(op == -1), right = ~mean(op == 1)),
  record   = "globals", until = ~mean(op == 0) %in% c(0, 1), progress = FALSE
)

end <- sweep$model[!duplicated(sweep$model[c("z", ".rep")], fromLast = TRUE), ]
stopifnot(end$centre %in% c(0, 1))
end$all_centre  <- end$centre == 1
end$all_extreme <- pmax(end$left, end$right) == 1
end$frozen      <- end$left * end$right > 0
tab <- aggregate(cbind(all_centre, all_extreme, frozen) ~ z, data = end, FUN = mean)
tab[2:4] <- round(tab[2:4], 3)
cat("100 agents, equal numbers of left and right, 400 seeds; share of runs\n\n")
print(tab, row.names = FALSE)

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))
long <- do.call(rbind, lapply(c("all_centre", "all_extreme", "frozen"), function(v) {
  data.frame(z = tab$z, share = tab[[v]], ending = v)
}))
long$ending <- c(all_centre = "all centrist", all_extreme = "one extreme",
                 frozen = "frozen left and right")[long$ending]
p <- ggplot(long, aes(z, share, colour = ending)) +
  geom_abline(linetype = "dashed", colour = "grey50") +
  geom_line(linewidth = 0.7) + geom_point(size = 2.2) +
  scale_colour_manual(values = c("#0072B2", "#D55E00", "#009E73", "#CC79A7")) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot",
        legend.position = "bottom") +
  labs(title = "Constrained voter: few centrists leave a frozen left-right split",
       subtitle = "100 agents, 400 seeds (dashed = exact chance of centrist consensus)",
       x = "initial share of centrists", y = "share of runs", colour = NULL)
print(p)
ggsave(fig_file("ns-76-constrained-voter.png"), p, width = 7, height = 4.5, dpi = 150, bg = "white")
