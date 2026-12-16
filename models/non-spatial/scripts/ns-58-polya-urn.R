# 58. Polya Urn & Increasing Returns  (Polya 1930, Annales de l'IHP 1: 117-161;
#     Arthur, Ermoliev & Kaniovski 1987, EJOR 30(3): 294-303;
#     Arthur 1989, Economic Journal 99: 116-131)
#
# Sequential technology adoption starting from 1 adopter each of A and B.
# Each new adopter chooses A with probability nA^alpha / (nA^alpha + nB^alpha),
# then increments the chosen technology's tally.
#
# Reported: final market-share distribution across 300 runs for three feedback
# exponents — diminishing returns (alpha = 0.5: 50/50 split), linear Polya urn
# (alpha = 1.0: Uniform(0, 1), sd = 1/sqrt(12) = 0.289), and increasing returns
# (alpha = 2.0: path-dependent lock-in near 0 or 1).

library(tidyABM)

urn <- abm_setup(
  agents  = abm_agents(n = 100L, choice = NA_character_),
  globals = list(nA = 1, nB = 1, alpha_exp = 1)
)

go <- abm_go(
  abm_sequential(
    choice ~ if_else(runif(1) < nA^alpha_exp / (nA^alpha_exp + nB^alpha_exp), "A", "B"),
    nA ~ nA + (choice == "A"),
    nB ~ nB + (choice == "B")
  )
)

sweep <- abm_run(
  urn, go, ticks = 1,
  params   = list(alpha_exp = c(0.5, 1.0, 2.0)),
  reps     = 300, seed = 1,
  measures = list(share_A = ~nA / (nA + nB)),
  record   = "globals", progress = FALSE
)

end <- sweep$model[sweep$model$tick == 1, ]
alphas <- sort(unique(end$alpha_exp))
cat("100 sequential adopters, initial (nA, nB) = (1, 1), 300 seeds\n\n")
tab <- data.frame(
  alpha   = alphas,
  mean    = round(vapply(alphas, function(a) mean(end$share_A[end$alpha_exp == a]), numeric(1)), 3),
  sd      = round(vapply(alphas, function(a) sd(end$share_A[end$alpha_exp == a]), numeric(1)), 3),
  lock_in = round(vapply(alphas, function(a) {
    s <- end$share_A[end$alpha_exp == a]
    mean(s < 0.1 | s > 0.9)
  }, numeric(1)), 3)
)
print(tab, row.names = FALSE)
cat("\n  alpha = 0.5 concentrates at 0.50; alpha = 1.0 reproduces Polya's Uniform(0, 1)\n")
cat("  (theoretical sd = 0.289); alpha = 2.0 locks in to monopoly in >94% of runs.\n")

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

end$panel <- factor(
  sprintf("alpha = %.1f (%s)", end$alpha_exp,
          c("diminishing", "linear Polya", "increasing")[match(end$alpha_exp, alphas)]),
  levels = c("alpha = 0.5 (diminishing)", "alpha = 1.0 (linear Polya)",
             "alpha = 2.0 (increasing)")
)

p <- ggplot(end, aes(share_A)) +
  geom_histogram(breaks = seq(0, 1, by = 0.05), fill = "#0072B2", colour = "white") +
  facet_wrap(~panel, scales = "free_y") +
  scale_x_continuous(limits = c(0, 1)) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot") +
  labs(title = "Polya urn & increasing returns: final market share of technology A",
       subtitle = "100 sequential adopters from (1, 1), 300 seeds per exponent",
       x = "final share of A", y = "runs")
print(p)
ggsave(fig_file("ns-58-polya-urn.png"), p, width = 8.5, height = 3.8,
       dpi = 150, bg = "white")
