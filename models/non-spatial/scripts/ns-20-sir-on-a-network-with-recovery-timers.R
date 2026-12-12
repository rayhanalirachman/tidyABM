# 20. SIR on a network with recovery timers
#
# A duration-based state machine is a counter column plus two rules, and needs
# nothing beyond `abm_neighbours()`. Reported: the epidemic threshold, three
# values of beta either side of R0 = 1.
library(tidyABM)

sir <- abm_setup(
  agents  = abm_agents(n = 1000,
                       state = ~c("infected", rep("susceptible", n - 1)),
                       timer = 0),
  network = abm_network(type = "regular", degree = 6),
  globals = list(beta = 0.03, duration = 8))

go <- abm_go(
  abm_neighbours(inf_nbrs ~ sum(state == "infected")),
  abm_rules(state ~ "infected", when = state == "susceptible" &
              runif(n()) < 1 - (1 - beta)^coalesce(inf_nbrs, 0)),
  abm_rules(timer ~ timer + 1, when = state == "infected"),
  abm_rules(state ~ "recovered", when = state == "infected" & timer > duration)
)

result <- abm_run(sir, go, ticks = 100, seed = 2,
                  params   = list(beta = c(0.01, 0.03, 0.06)),
                  measures = list(n    = ~sum(state == "infected"),
                                  ever = ~mean(state != "susceptible")),
                  record   = "globals")

cat("1000 agents, 6-regular network, one seed case, recovery after 8 ticks\n")
cat(sprintf("R0 = beta * degree * duration = beta * %d\n\n", 6 * 8))
cat(sprintf("%-8s %8s %14s %12s %10s\n", "beta", "R0", "ever infected",
            "peak cases", "peak tick"))

runs <- list()
for (beta in c(0.01, 0.03, 0.06)) {
  inf <- result$model[result$model$beta == beta, c("tick", "n", "ever")]
  ever <- inf$ever[inf$tick == 100]
  cat(sprintf("%-8.2f %8.1f %13.1f%% %12d %10d\n", beta, beta * 6 * 8,
              100 * ever, max(inf$n), inf$tick[which.max(inf$n)]))
  inf$beta <- sprintf("beta = %.2f", beta)
  runs[[length(runs) + 1]] <- inf
}
cat("\nbelow R0 = 1 the seed case burns out; above it the epidemic takes the\n")
cat("whole network\n")

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

d <- do.call(rbind, runs)

p <- ggplot(d, aes(tick, n, colour = beta)) +
  geom_line(linewidth = 0.7) +
  theme_minimal() +
  labs(title = "SIR on a network: an epidemic threshold at R0 = 1",
       subtitle = "1000 agents, degree 6, recovery after 8 ticks",
       x = "tick", y = "simultaneous cases", colour = NULL)
print(p)
ggsave(fig_file("ns-20-sir-on-a-network-with-recovery-timers.png"), p,
       width = 6, height = 4, dpi = 120)
