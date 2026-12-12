# 21. Genetic Drift / Wright-Fisher  (NetLogo GenDrift P Global)
#
# One rule. With no match standing, `abm_rules()` sees the whole population, so
# `sample(allele, n(), replace = TRUE)` is literally the Wright-Fisher operator.
#
# Reported: the five-allele run, and the 120-replicate check that an allele
# starting at frequency p fixes with probability p.
library(tidyABM)

drift <- abm_setup(agents = abm_agents(
  n = 200, allele = ~sample(1:5, n, replace = TRUE)))
drift30 <- abm_setup(agents = abm_agents(
  n = 200, allele = ~as.integer(seq_len(n) <= 60)))   # 30% carry allele 1

go <- abm_go(abm_rules(allele ~ sample(allele, n(), replace = TRUE)))

result <- abm_run(drift, go, ticks = 800, seed = 3, record = "globals",
                  measures = list(a1 = ~sum(allele == 1L), a2 = ~sum(allele == 2L),
                                  a3 = ~sum(allele == 3L), a4 = ~sum(allele == 4L),
                                  a5 = ~sum(allele == 5L)))

counts <- do.call(rbind, lapply(1:5, function(a)
  data.frame(allele = factor(a), tick = result$model$tick,
             n = result$model[[paste0("a", a)]])))

cat("200 agents, five alleles, 800 ticks\n\n")
cat(sprintf("%-6s %8s %s\n", "tick", "alive", "counts"))
for (t in c(0, 50, 100, 200, 400, 800)) {
  r <- result$model[result$model$tick == t, ]
  tab <- c(r$a1, r$a2, r$a3, r$a4, r$a5)
  cat(sprintf("%-6d %8d %s\n", t, sum(tab > 0),
              paste(sprintf("%3d", as.integer(tab)), collapse = " ")))
}

cat("\nFixation probability: 120 replicates starting at 30/70\n\n")
fix_res <- abm_run(drift30, go, ticks = 800, seed = 1, reps = 120,
                   measures = list(freq1 = ~mean(allele)), record = "globals")
end_f <- fix_res$model[fix_res$model$tick == 800, ]
fixed <- end_f$freq1 > 0.5
cat(sprintf("minority allele fixed in %d of 120 runs (%.0f%%); theory says 30%%\n",
            sum(fixed), 100 * mean(fixed)))

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

p <- ggplot(counts, aes(tick, n, colour = allele)) +
  geom_line(linewidth = 0.5) +
  theme_minimal() +
  labs(title = "Genetic drift: fixation is certain, the winner is not",
       subtitle = "200 agents, five alleles, resampled every tick",
       x = "tick", y = "agents carrying the allele", colour = "allele")
print(p)
ggsave(fig_file("ns-21-genetic-drift-wright-fisher.png"), p,
       width = 6, height = 4, dpi = 120)
