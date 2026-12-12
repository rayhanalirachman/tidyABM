library(tidyABM)
library(rlang)

# 35. Simple Genetic Algorithm (Wilensky 1998, NetLogo Computer Science) ----
# Bit-string chromosomes evolve toward all-ones under tournament selection,
# single-point crossover and per-bit mutation. The chromosome is one list
# column, a bit vector per agent.

# tournament of three: the fittest of three random draws becomes a parent
tournament <- function(out) {
  list(
    abm_rules(t1 ~ sample(n(), n(), replace = TRUE),
              t2 ~ sample(n(), n(), replace = TRUE),
              t3 ~ sample(n(), n(), replace = TRUE)),
    abm_rules(new_formula(sym(out), expr(
      if_else(fitness[t1] >= fitness[t2] & fitness[t1] >= fitness[t3], t1,
              if_else(fitness[t2] >= fitness[t3], t2, t3)))))
  )
}

pop <- abm_setup(
  agents  = abm_agents(n = 100, genome = ~lapply(seq_len(n), function(i)
                                           sample(0:1, L, replace = TRUE)),
                       fitness = 0),
  globals = list(mut = 0.03, xover = 0.7, L = 20)
)

go <- abm_go(
  abm_rules(fitness ~ vapply(genome, sum, numeric(1))),
  tournament("p1"), tournament("p2"),
  abm_rules(cross  ~ sample(L, n(), replace = TRUE),
            sexual ~ runif(n()) < xover),
  # single-point crossover: the first `cross` bits from one parent, the rest
  # from the other. genome[p1] and genome[p2] are the parents' genomes, so
  # the whole generation is bred in one rule and reads the *old* one.
  abm_rules(genome ~ Map(
    function(g1, g2, s, k) if (!s) g1 else c(g1[seq_len(k)], g2[-seq_len(k)]),
    genome[p1], genome[p2], sexual, cross)),
  abm_rules(genome ~ lapply(genome, function(g)
    if_else(runif(L) < mut, 1L - g, g))),
  abm_rules(fitness ~ vapply(genome, sum, numeric(1))))

result <- abm_run(pop, go, ticks = 100, seed = 1,
                  params   = list(mut = c(0.01, 0.03, 0.1, 0.3)),
                  measures = list(best     = ~max(fitness),
                                  mean_fit = ~mean(fitness)),
                  record   = "globals")

m03 <- result$model[result$model$mut == 0.03, ]
best <- setNames(m03$best, m03$tick)
mean_fit <- setNames(m03$mean_fit, m03$tick)
cat("best fitness by generation :", best[c(6, 11, 21, 51, 101)], "of 20\n")
cat("mean fitness by generation :", round(mean_fit[c(6, 11, 21, 51, 101)], 1), "\n")
cat("first generation at the optimum:",
    names(best)[which(best == 20)[1]], "\n")
cat("optimum held from then on     :",
    all(best[which(best == 20)[1]:length(best)] == 20), "\n")

for (mu in c(0.01, 0.03, 0.1, 0.3)) {
  fin <- result$model[result$model$mut == mu & result$model$tick == 100, ]
  cat(sprintf("mutation %.2f  best %2d  mean %.1f\n",
              mu, as.integer(fin$best), fin$mean_fit))
}

# --- figure ---------------------------------------------------------------
# Time series: best and mean fitness by generation, against the optimum of 20.
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

d <- rbind(
  data.frame(generation = as.integer(names(best)),     what = "best",
             fitness = as.numeric(best)),
  data.frame(generation = as.integer(names(mean_fit)), what = "mean",
             fitness = as.numeric(mean_fit)))
d <- d[!is.na(d$fitness), ]

fig <- ggplot(d, aes(generation, fitness, colour = what)) +
  geom_hline(yintercept = 20, linetype = "dashed", colour = "grey50") +
  geom_line(linewidth = 0.7) +
  theme_minimal() +
  labs(title = "Simple GA: 20-bit chromosomes climb to all-ones",
       subtitle = "100 organisms, tournament of three, 3% per-bit mutation",
       x = "generation", y = "fitness (bits set)", colour = NULL)
print(fig)
ggsave(fig_file("ns-35-simple-genetic-algorithm.png"), fig, width = 6, height = 4,
       dpi = 120)
