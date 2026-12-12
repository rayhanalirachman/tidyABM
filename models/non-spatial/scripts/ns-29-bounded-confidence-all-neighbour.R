library(tidyABM)

# 29. Hegselmann & Krause (2002) bounded confidence, all-neighbour averaging
pop <- abm_setup(agents  = abm_agents(n = 500, opinion = ~runif(n)),
                 globals = list(eps = 0.20), seed = 42)

# "the mean opinion of everyone within eps of me" is a neighbourhood in
# opinion space rather than in a network, which is what `within =` says. The
# agent is inside its own -- the condition holds of it -- which is what
# Hegselmann and Krause mean by a confidence set.
go <- abm_go(
  abm_neighbours(opinion ~ mean(opinion),
                 within = abs(opinion - own_opinion) <= eps)
)

clusters <- function(x, tol = 1e-6) {
  sum(diff(sort(x)) > tol) + 1L
}

result <- abm_run(pop, go, ticks = 50, seed = 1,
                  params = list(eps = c(0.30, 0.25, 0.20, 0.15, 0.10, 0.05)),
                  record = "final")

sweep <- do.call(rbind, lapply(c(0.30, 0.25, 0.20, 0.15, 0.10, 0.05),
  function(eps) {
    k <- clusters(result$agents$opinion[result$agents$eps == eps])
    cat(sprintf("eps = %.2f  clusters = %d   1/(2*eps) = %.1f\n",
                eps, k, 1 / (2 * eps)))
    data.frame(eps = eps, clusters = k, predicted = 1 / (2 * eps))
  }))

# --- figure ---------------------------------------------------------------
# Parameter sweep: cluster count against the confidence radius, against the
# 1/(2 eps) rule.
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

fd <- rbind(
  data.frame(eps = sweep$eps, what = "observed",     k = sweep$clusters),
  data.frame(eps = sweep$eps, what = "1 / (2 eps)",  k = sweep$predicted))

fig <- ggplot(fd, aes(eps, k, colour = what)) +
  geom_line(linewidth = 0.7) + geom_point() +
  theme_minimal() +
  labs(title = "Hegselmann-Krause: consensus clusters scale as 1 / (2 eps)",
       subtitle = "500 agents, all-neighbour averaging, 50 ticks",
       x = "confidence radius eps", y = "opinion clusters", colour = NULL)
print(fig)
ggsave(fig_file("ns-29-bounded-confidence-all-neighbour.png"), fig,
       width = 6, height = 4, dpi = 120)
