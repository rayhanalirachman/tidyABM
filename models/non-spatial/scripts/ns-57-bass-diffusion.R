# 57. Bass Diffusion  (Bass 1969, Management Science 15(5): 215-227)
#
# New-product adoption driven by external innovation (p_innov) and internal
# word-of-mouth imitation proportional to the current adopter share F_t
# (q_imit * F_t). Each tick, non-adopters adopt with discrete-time hazard
# 1 - exp(-(p_innov + q_imit * F_t)), matching the continuous-time Bass ODE
# dF/dt = (p + q F)(1 - F).
#
# Reported: agent-based S-curves across three imitation strengths compared
# against Bass's closed-form solution F(t) = (1 - exp(-(p+q)t)) /
# (1 + (q/p) exp(-(p+q)t)) and peak-adoption time t* = log(q/p) / (p+q).

library(tidyABM)

market <- abm_setup(
  agents  = abm_agents(n = 2000L, adopted = FALSE),
  globals = list(p_innov = 0.03, q_imit = 0.38, step_dt = 0.2, F_t = 0)
)

go <- abm_go(
  abm_global(F_t ~ mean(adopted)),
  abm_rules(
    adopted ~ TRUE,
    when = !adopted & runif(n()) < 1 - exp(-step_dt * (p_innov + q_imit * F_t))
  )
)

sweep <- abm_run(
  market, go, ticks = 125,
  params   = list(q_imit = c(0.15, 0.38, 0.60)),
  reps     = 20, seed = 1,
  measures = list(F_sim = ~mean(adopted)),
  record   = "globals", progress = FALSE
)

bass_closed <- function(t, p, q) (1 - exp(-(p + q) * t)) / (1 + (q / p) * exp(-(p + q) * t))

qs <- sort(unique(sweep$model$q_imit))
sim_agg <- aggregate(F_sim ~ q_imit + tick, data = sweep$model, FUN = mean)
sim_agg$time <- sim_agg$tick * 0.2
sim_agg$F_exact <- bass_closed(sim_agg$time, 0.03, sim_agg$q_imit)

cat("2000 agents, p_innov = 0.03, dt = 0.2 (t = 0..25), 20 seeds\n\n")
tab <- data.frame(
  q_imit      = qs,
  t_peak      = round(log(qs / 0.03) / (0.03 + qs), 2),
  F_t10_sim   = round(vapply(qs, function(q) sim_agg$F_sim[sim_agg$q_imit == q & sim_agg$tick == 50], numeric(1)), 3),
  F_t10_exact = round(bass_closed(10, 0.03, qs), 3),
  max_err     = round(vapply(qs, function(q) {
    d <- sim_agg[sim_agg$q_imit == q, ]
    max(abs(d$F_sim - d$F_exact))
  }, numeric(1)), 3)
)
print(tab, row.names = FALSE)
cat("\n  Mean agent-based adoption tracks Bass's closed-form S-curve closely;\n")
cat("  higher imitation q steepens adoption and pulls the peak t* earlier.\n")

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

sim_agg$label <- factor(sprintf("q = %.2f", sim_agg$q_imit),
                        levels = sprintf("q = %.2f", qs))
pts <- sim_agg[sim_agg$tick %% 5 == 0, ]

p <- ggplot(sim_agg, aes(time, colour = label)) +
  geom_line(aes(y = F_exact), linetype = "dashed", linewidth = 0.6) +
  geom_point(data = pts, aes(y = F_sim), size = 1.8) +
  scale_colour_manual(values = c("#0072B2", "#D55E00", "#009E73")) +
  scale_y_continuous(limits = c(0, 1)) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot",
        legend.position = "bottom") +
  labs(title = "Bass diffusion: agent-based S-curves vs closed-form solution",
       subtitle = "2000 agents, p = 0.03, dt = 0.2, 20 seeds (points = ABM mean, dashed = Bass 1969 exact)",
       x = "time (t)", y = "cumulative adopter share F(t)", colour = "imitation rate")
print(p)
ggsave(fig_file("ns-57-bass-diffusion.png"), p, width = 7, height = 4.5,
       dpi = 150, bg = "white")
