# 56. Predator-prey without space (Lotka 1925; Volterra 1926;
#     after Wilensky 1997, NetLogo Wolf Sheep Predation)
library(tidyABM)

pp_world <- abm_setup(
  agents = list(
    sheep  = abm_agents(n = 250, energy = 0),
    wolves = abm_agents(n = 175, energy = ~runif(n, 1, gain))
  ),
  globals = list(n_sheep = 250, n_wolves = 175,
                 sheep_rep = 0.03, wolf_rep = 0.02, catch = 0.04,
                 gain = 30, K = 1250, area = 300)
)

# The pairing mode *is* the functional response. "opposite_group" makes
# min(S, W) encounters, which is ratio-dependent; filtering the hunters by
# sheep density first makes S*W/area of them, which is mass action.
pp_steps <- function(response = c("mass_action", "ratio")) {
  response <- match.arg(response)
  hunt <- if (response == "mass_action") {
    abm_match(pair = "opposite_group", sides = .group,
              eligible = .group == "sheep" | runif(n()) < n_sheep / area,
              abm_rules(caught ~ runif(1) < catch))
  } else {
    abm_match(pair = "opposite_group", sides = .group,
              abm_rules(caught ~ runif(1) < catch))
  }
  list(
    abm_global(n_sheep  ~ sum(.group == "sheep"),
               n_wolves ~ sum(.group == "wolves")),
    abm_rules(caught ~ FALSE),
    hunt,
    abm_rules(energy ~ if_else(.group == "wolves" & caught, energy + gain,
                               energy - (.group == "wolves"))),
    abm_death(when = (.group == "sheep" & caught) |
                     (.group == "wolves" & energy <= 0)),
    abm_birth(when = .group == "sheep" &
                     runif(n()) < sheep_rep * (1 - n_sheep / K)),
    abm_birth(when = .group == "wolves" & runif(n()) < wolf_rep,
              cost = energy ~ energy / 2)
  )
}

go_mass  <- abm_go(pp_steps("mass_action"))
go_ratio <- abm_go(pp_steps("ratio"))

if (sys.nframe() == 0L) {
  cat("mass action: S* = area / (catch * gain), W* = (r * area / catch)(1 - S*/K)\n")
  cat("Lotka-Volterra: the predator peak lags the prey peak by a quarter cycle\n\n")
  # everything this model reports is a count per tick, and the population it
  # is counting can reach tens of thousands. `record = "globals"` keeps the two
  # counts and none of the agents.
  r <- abm_run(pp_world, go_mass, ticks = 2000, seed = 1, record = "globals")
  g <- r$model[-1, ]; h <- g[g$tick > 200, ]
  sp <- stats::spectrum(h$n_sheep, plot = FALSE, spans = 7)
  per <- 1 / sp$freq[which.max(sp$spec)]
  cc <- stats::ccf(h$n_sheep, h$n_wolves, lag.max = 400, plot = FALSE)
  lag <- cc$lag[which.max(cc$acf)]
  cat(sprintf("%-14s %8s %8s %8s %8s\n", "", "mean", "min", "max", "predicted"))
  cat(sprintf("%-14s %8.0f %8.0f %8.0f %8.0f\n", "sheep",
              mean(h$n_sheep), min(h$n_sheep), max(h$n_sheep), 300 / (0.04 * 30)))
  cat(sprintf("%-14s %8.0f %8.0f %8.0f %8.0f\n", "wolves",
              mean(h$n_wolves), min(h$n_wolves), max(h$n_wolves),
              0.03 * 300 / 0.04 * (1 - 250 / 1250)))
  cat(sprintf("\nperiod %.0f ticks; predator lag %.0f ticks (a quarter cycle is %.0f)\n",
              per, -lag, per / 4))

  cat("\nratio-dependent pairing, same parameters:\n")
  r2 <- abm_run(pp_world, go_ratio, ticks = 1000, seed = 1, record = "globals")
  g2 <- r2$model[-1, ]; h2 <- g2[g2$tick > 500, ]
  cat(sprintf("sheep %.0f [%d, %d]   wolves %.0f [%d, %d]\n",
              mean(h2$n_sheep), min(h2$n_sheep), max(h2$n_sheep),
              mean(h2$n_wolves), min(h2$n_wolves), max(h2$n_wolves)))

  # --- figure ---------------------------------------------------------------
  # Time series: both populations against tick. The quarter-period lag is the
  # whole result, and it is visible as the offset between the two curves.
  library(ggplot2)

  .file <- grep("^--file=", commandArgs(), value = TRUE)
  source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

  d <- rbind(data.frame(tick = g$tick, species = "sheep",
                        n = g$n_sheep),
             data.frame(tick = g$tick, species = "wolves",
                        n = g$n_wolves))
  d <- d[d$tick > 0 & d$tick <= 1200, ]

  fig <- ggplot(d, aes(tick, n, colour = species)) +
    geom_line(linewidth = 0.5) +
    theme_minimal() +
    labs(title = "Predator and prey without space: the wolves trail the sheep",
         subtitle = "mass action; period about 600 ticks, lag about 150",
         x = "tick", y = "population", colour = NULL)
  print(fig)
  ggsave(fig_file("ns-56-predator-prey.png"), fig, width = 6, height = 4, dpi = 120)
}
