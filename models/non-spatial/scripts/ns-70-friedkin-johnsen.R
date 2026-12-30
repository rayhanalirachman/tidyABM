# 70. Friedkin-Johnsen Influence with Stubbornness  (Friedkin & Johnsen 1990,
#     Journal of Mathematical Sociology 15(3-4): 193-206)
#
# DeGroot averaging in which nobody forgets where they started: each tick an
# agent moves to s * (mean of its neighbours) + (1 - s) * (its first opinion).
# The susceptibility s is shared. Disagreement then survives for every s < 1,
# at the fixed point x = (1 - s) (I - s W)^-1 x0.
#
# Reported: the spread of final opinions across s, and the largest distance of
# any agent from the exact fixed point.

library(tidyABM)

world <- abm_setup(
  agents  = abm_agents(n = 200L, x = ~runif(n), x0 = ~x, heard = 0),
  network = abm_network(type = "regular", degree = 6),
  globals = list(s = 0.5)
)

go <- abm_go(
  abm_neighbours(heard ~ mean(x)),
  abm_rules(x ~ s * heard + (1 - s) * x0)
)

fixed_point <- function(result, s) {
  a <- result$agents[result$agents$tick == max(result$agents$tick), ]
  e <- abm_edges(result)
  w <- matrix(0, nrow(a), nrow(a))
  w[cbind(match(e$from, a$.id), match(e$to, a$.id))] <- 1
  w <- pmax(w, t(w))
  w <- w / rowSums(w)
  exact <- solve(diag(nrow(a)) - s * w, (1 - s) * a$x0)
  data.frame(s = s, sd_start = sd(a$x0), sd_end = sd(a$x),
             max_error = max(abs(a$x - exact)))
}

one_run <- function(s) {
  fixed_point(abm_run(world, go, ticks = 400, params = list(s = s), seed = 1,
                      record = "final", progress = FALSE), s)
}

tab <- do.call(rbind, lapply(c(0, 0.25, 0.5, 0.75, 0.9, 0.99), one_run))
tab$sd_start  <- round(tab$sd_start, 3)
tab$sd_end    <- round(tab$sd_end, 3)
tab$max_error <- signif(tab$max_error, 2)
cat("200 agents, 6-regular network, 400 ticks\n\n")
print(tab, row.names = FALSE)

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

p <- ggplot(tab, aes(s, sd_end)) +
  geom_line(linewidth = 0.7, colour = "#0072B2") +
  geom_point(size = 2.4, colour = "#0072B2") +
  scale_y_continuous(limits = c(0, NA)) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot") +
  labs(title = "Friedkin-Johnsen: disagreement survives as long as anyone is stubborn",
       subtitle = "200 agents, 6-regular network, tick 400",
       x = "susceptibility to others (s)", y = "standard deviation of final opinions")
print(p)
ggsave(fig_file("ns-70-friedkin-johnsen.png"), p, width = 7, height = 4.5, dpi = 150, bg = "white")
