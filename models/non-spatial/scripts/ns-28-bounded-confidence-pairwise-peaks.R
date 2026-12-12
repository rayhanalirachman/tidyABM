library(tidyABM); library(dplyr)

pop <- abm_setup(agents  = abm_agents(n = 1000, opinion = ~runif(n)),
                 globals = list(d = 0.2, mu = 0.5), seed = 42)
go <- abm_go(
  abm_match(pair = "random",
    abm_rules(opinion ~ if_else(abs(opinion - partner_opinion) < d,
                                opinion + mu * (partner_opinion - opinion), opinion)))
)

peaks <- function(x, tol = 0.02) {
  x <- sort(x)
  g <- cumsum(c(TRUE, diff(x) > tol))
  tab <- tapply(x, g, function(v) c(centre = mean(v), share = length(v) / length(x)))
  do.call(rbind, tab)
}

result <- abm_run(pop, go, ticks = 600, seed = 1,
                  params = list(d = c(0.5, 0.3, 0.25, 0.2, 0.15, 0.1)),
                  record = "final")

found <- lapply(c(0.5, 0.3, 0.25, 0.2, 0.15, 0.1), function(d) {
  p <- peaks(result$agents$opinion[result$agents$d == d])
  major <- p[p[, "share"] >= 0.05, , drop = FALSE]
  cat(sprintf("d=%.2f  1/(2d)=%.2f  major peaks=%d  at %s (shares %s)\n",
      d, 1/(2*d), nrow(major),
      paste(round(major[, "centre"], 2), collapse = ","),
      paste(round(major[, "share"], 2), collapse = ",")))
  data.frame(d = d, centre = major[, "centre"], share = major[, "share"])
})
sweep <- do.call(rbind, found)

# --- figure ---------------------------------------------------------------
# Where the mass actually sits: every major peak, at the d that produced it,
# sized by the share of the population it holds.
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

fig <- ggplot(sweep, aes(d, centre, size = share)) +
  geom_point(alpha = 0.8) +
  theme_minimal() +
  labs(title = "Deffuant: major opinion peaks, by confidence bound",
       subtitle = "1000 agents, mu = 0.5, 600 ticks; peaks holding >= 5%",
       x = "confidence bound d", y = "peak location", size = "share")
print(fig)
ggsave(fig_file("ns-28-bounded-confidence-pairwise-peaks.png"), fig,
       width = 6, height = 4, dpi = 120)
