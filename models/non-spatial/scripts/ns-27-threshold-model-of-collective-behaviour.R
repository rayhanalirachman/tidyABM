library(tidyABM)

# 27. Granovetter (1978) threshold model of collective behaviour ------------
# Each agent has a threshold: the number of OTHER people already rioting that
# it needs to see before it joins. Everyone updates simultaneously against
# last tick's count.

crowd_of <- function(thresholds) abm_setup(
  agents  = abm_agents(n = length(thresholds), threshold = thresholds,
                       rioting = FALSE),
  globals = list(n_rioting = 0)
)

go <- abm_go(
  abm_rules(rioting ~ n_rioting >= threshold),
  abm_global(n_rioting ~ sum(rioting))
)

# Granovetter's own example: thresholds 0,1,2,...,99 -> everyone riots
r_uniform <- abm_run(crowd_of(0:99), go, ticks = 120, seed = 1, record = "globals")
cat("uniform 0..99 final rioters:",
    r_uniform$model$n_rioting[r_uniform$model$tick == 120], "\n")

# one person changed: the agent with threshold 1 now has threshold 2
bumped <- 0:99; bumped[2] <- 2
r_bumped <- abm_run(crowd_of(bumped), go, ticks = 120, seed = 1, record = "globals")
cat("with the 1 changed to a 2:",
    r_bumped$model$n_rioting[r_bumped$model$tick == 120], "\n")

# the cascade itself
cat("cascade (uniform):",
    head(r_uniform$model$n_rioting, 12), "\n")

# --- figure ---------------------------------------------------------------
# The cascade itself: the number rioting against tick, for the two crowds that
# differ by one person's threshold.
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

curve_of <- function(m, lab) data.frame(
  crowd = lab, tick = m$tick, rioting = m$n_rioting)

d <- rbind(curve_of(r_uniform$model, "thresholds 0..99"),
           curve_of(r_bumped$model,  "the 1 changed to a 2"))
d <- d[d$tick <= 15, ]

p <- ggplot(d, aes(tick, rioting, colour = crowd)) +
  geom_line(linewidth = 0.7) + geom_point(size = 1) +
  theme_minimal() +
  labs(title = "Granovetter: one person's threshold decides the whole crowd",
       subtitle = "100 agents; everyone riots, or three people do",
       x = "tick", y = "rioting", colour = NULL)
print(p)
ggsave(fig_file("ns-27-threshold-model-of-collective-behaviour.png"), p,
       width = 6, height = 4, dpi = 120)
