# 51. Imitation dynamics of vaccination behaviour on social networks
#     (Fu, Rosenbloom, Wang & Nowak 2011, Proc. R. Soc. B 278: 42-49)
library(tidyABM)

vax_world <- abm_setup(
  agents  = abm_agents(n = 500, vax = ~runif(n) < 0.5, state = "S",
                       payoff = 0, infected = FALSE),
  network = abm_network(type = net_type, degree = 6),
  globals = list(net_type = "regular", cost = 0.2, r = 0.4, g = 0.4,
                 i0 = 5L, beta = 10)
)

go <- abm_go(
  # a season starts: the vaccinated are immune, a few others are seeded
  abm_rules(state ~ if_else(vax, "V", "S"), infected ~ FALSE),
  abm_rules(state ~ {
    s <- state; k <- which(s == "S")
    if (length(k)) s[sample(k, min(i0, length(k)))] <- "I"
    s
  }),
  # ...and the epidemic runs to the end before anyone reconsiders
  abm_repeat(
    abm_neighbours(exposure ~ sum(state == "I")),
    abm_rules(state ~ case_when(
      state == "S" & runif(n()) < 1 - (1 - r)^coalesce(exposure, 0L) ~ "E",
      state == "I" & runif(n()) < g ~ "R",
      TRUE ~ state)),
    abm_rules(state ~ if_else(state == "E", "I", state),
              infected ~ infected | state %in% c("I", "R")),
    until = sum(state == "I") == 0,
    max = 5000
  ),
  # payoffs, then everyone copies a neighbour with the Fermi rule
  abm_rules(payoff ~ if_else(vax, -cost, if_else(infected, -1, 0))),
  abm_match(pair = "network",
    abm_rules(vax ~ if_else(!is.na(.partner) &
                            runif(1) < 1 / (1 + exp(-beta * (partner_payoff - payoff))),
                            partner_vax, vax)))
)

if (sys.nframe() == 0L) {
  cat("N = 500, mean degree 6, r = 0.4, g = 0.4, 2 seeds, 100 seasons\n\n")
  cat(sprintf("%12s %8s %12s %12s\n", "network", "cost", "vaccinated",
              "infected"))
  nets  <- c("regular", "poisson", "scale_free")
  costs <- c(0.05, 0.1, 0.2, 0.4, 0.8)
  res <- abm_run(vax_world, go, ticks = 100, seed = 1,
                 params   = list(net_type = nets, cost = costs), reps = 2,
                 measures = list(coverage = ~mean(vax),
                                 attack   = ~mean(infected & !vax)),
                 record   = "globals")$model
  sweep <- list()
  for (nt in nets) {
    for (cc in costs) {
      g <- res[res$net_type == nt & res$cost == cc & res$tick > 50, ]
      o <- c(mean(g$coverage), mean(g$attack))
      cat(sprintf("%12s %8.2f %12.3f %12.3f\n", nt, cc, o[1], o[2]))
      sweep[[length(sweep) + 1]] <- data.frame(network = nt, cost = cc,
                                               coverage = o[1], attack = o[2])
    }
  }
  sweep <- do.call(rbind, sweep)

  # --- figure -------------------------------------------------------------
  # Parameter sweep: vaccine uptake against its relative cost, on the three
  # network types. Uptake falls with cost, and the network shape matters.
  library(ggplot2)

  .file <- grep("^--file=", commandArgs(), value = TRUE)
  source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

  fig <- ggplot(sweep, aes(cost, coverage, colour = network)) +
    geom_line(linewidth = 0.7) + geom_point() +
    ylim(0, 1) +
    theme_minimal() +
    labs(title = "Vaccination by imitation: uptake falls as the vaccine costs more",
         subtitle = "500 agents, mean degree 6, r = 0.4, g = 0.4, 100 seasons",
         x = "relative cost of vaccinating", y = "share vaccinated",
         colour = NULL)
  print(fig)
  ggsave(fig_file("ns-51-vaccination-imitation.png"), fig, width = 6, height = 4,
         dpi = 120)
}
