# 65. Bush-Mosteller Learning in PD  (Bush & Mosteller 1955, Stochastic Models
#     for Learning; Macy & Flache 2002, PNAS 99(Suppl 3): 7229-7236)
#
# Fixed dyads play an Iterated Prisoner's Dilemma (R = 3, T = 4, P = 1, S = 0)
# using Bush-Mosteller reinforcement learning around an aspiration level `asp`.
# Payoffs above `asp` reinforce the action just taken; payoffs below `asp`
# inhibit it.
#
# Reported: cooperation share across aspiration levels asp in [0.5, 3.5] —
# mutual cooperation emerges when P < asp < R (making DD aversive and CC
# self-reinforcing), whereas asp < P locks in DD and asp > R destabilises CC.

library(tidyABM)

dyads <- abm_setup(
  agents  = abm_agents(n = 200L, p_c = 0.5, act = FALSE, pay = 0, stim = 0),
  network = abm_network(type = "regular", degree = 1),
  globals = list(asp = 2.0, l_rate = 0.25)
)

go <- abm_go(
  abm_rules(act ~ runif(n()) < p_c),
  abm_match(
    pair = "network",
    abm_rules(
      pay ~ case_when(
        act & partner_act  ~ 3,
        act & !partner_act ~ 0,
        !act & partner_act ~ 4,
        TRUE               ~ 1
      )
    )
  ),
  abm_rules(stim ~ pmax(-1, pmin(1, (pay - asp) / 3))),
  abm_rules(
    p_c ~ case_when(
      act  & stim >= 0 ~ p_c + l_rate * stim * (1 - p_c),
      act  & stim <  0 ~ p_c + l_rate * stim * p_c,
      !act & stim >= 0 ~ p_c - l_rate * stim * p_c,
      TRUE             ~ p_c - l_rate * stim * (1 - p_c)
    )
  )
)

sweep <- abm_run(
  dyads, go, ticks = 300,
  params   = list(asp = c(0.5, 1.5, 2.0, 2.5, 3.5)),
  reps     = 5, seed = 1,
  measures = list(coop = ~mean(act), mean_pc = ~mean(p_c)),
  record   = "globals", progress = FALSE
)

late <- sweep$model[sweep$model$tick > 200, ]
tab <- aggregate(cbind(coop, mean_pc) ~ asp, data = late, FUN = mean)
tab$coop    <- round(tab$coop, 3)
tab$mean_pc <- round(tab$mean_pc, 3)
cat("100 fixed dyads, PD (R=3, T=4, P=1, S=0), Bush-Mosteller l = 0.25, ticks 201-300\n\n")
print(tab, row.names = FALSE)
cat("\n  Cooperation peaks when P < asp < R (asp = 1.5-2.5), where DD is below\n")
cat("  aspiration and CC is self-reinforcing.\n")

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

p <- ggplot(tab, aes(asp, coop)) +
  geom_vline(xintercept = c(1, 3), linetype = "dashed", colour = "grey60") +
  geom_line(linewidth = 0.7, colour = "#0072B2") +
  geom_point(size = 2.4, colour = "#0072B2") +
  scale_y_continuous(limits = c(0, 1)) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot") +
  labs(title = "Bush-Mosteller reinforcement learning in Iterated PD",
       subtitle = "100 fixed dyads, R=3, T=4, P=1, S=0 (dashed = P and R)",
       x = "aspiration level (asp)", y = "cooperation share (ticks 201-300)")
print(p)
ggsave(fig_file("ns-65-reinforcement-pd.png"), p, width = 7, height = 4.5,
       dpi = 150, bg = "white")
