# 26. PD N-Person Iterated  (NetLogo Social Science, PD N-Person Iterated)
#
# Per-opponent memory is a directed `abm_relation()`, `grudge`: a row
# `(me -> them)` exists when `them` defected on `me`. `.grudge` tests it inside
# a match, and `abm_link()` / `abm_unlink()` update it directly.
#
# Reported: the three matchups, and in particular tit-for-tat's crossover
# against defect, which is the model's signature curve.
library(tidyABM)

pdn_setup <- function(strategies) {
  abm_setup(
    agents    = abm_agents(n = length(strategies), strategy = strategies,
                           score = 0, games = 0, defect_now = FALSE),
    relations = list(grudge = abm_relation(data.frame(from = integer(), to = integer())))
  )
}

go <- abm_go(
  abm_match(pair = "random",
    abm_rules(defect_now ~ case_when(
      strategy == "defect"    ~ TRUE,
      strategy == "cooperate" ~ FALSE,
      strategy == "random"    ~ runif(n()) < 0.5,
      TRUE                    ~ .grudge)),
    abm_rules(payoff ~ case_when(
      !defect_now & !partner_defect_now ~ 3,
      !defect_now &  partner_defect_now ~ 0,
       defect_now & !partner_defect_now ~ 5,
      TRUE                              ~ 1)),
    abm_rules(score ~ score + payoff, games ~ games + 1),
    # unforgiving latches a grudge; tit-for-tat also forgives
    abm_link(via = "grudge", to = .partner,
             when = strategy %in% c("unforgiving", "tit-for-tat") & partner_defect_now),
    abm_unlink(via = "grudge", to = .partner,
               when = strategy == "tit-for-tat" & !partner_defect_now))
)

half <- function(a, b) rep(c(a, b), each = 12)

# average payoff = cumulative score / cumulative games
avg <- function(r, strat, t) {
  d <- r[r$tick == t & r$strategy == strat, ]
  sum(d$score) / sum(d$games)
}

cat("N = 24, T=5 R=3 P=1 S=0, 400 ticks; average payoff = score / games\n\n")

cd <- abm_run(pdn_setup(half("cooperate", "defect")), go, ticks = 400, seed = 5,
              record = "final")
cat(sprintf("cooperate vs defect      defect %.2f, cooperate %.2f\n",
            avg(cd$agents, "defect", 400), avg(cd$agents, "cooperate", 400)))

tc <- abm_run(pdn_setup(half("tit-for-tat", "cooperate")), go, ticks = 400, seed = 5,
              record = "final")
cat(sprintf("tit-for-tat vs cooperate TFT %.2f, cooperate %.2f\n",
            avg(tc$agents, "tit-for-tat", 400), avg(tc$agents, "cooperate", 400)))

td <- abm_run(pdn_setup(half("tit-for-tat", "defect")), go, ticks = 400, seed = 5,
              record = "globals",
              measures = list(
                defect = ~sum(score[strategy == "defect"]) / sum(games[strategy == "defect"]),
                tft    = ~sum(score[strategy == "tit-for-tat"]) / sum(games[strategy == "tit-for-tat"])))
cat("tit-for-tat vs defect\n")
cat(sprintf("  %-8s %8s %8s\n", "tick", "defect", "TFT"))
for (t in c(5, 20, 100, 400)) {
  r <- td$model[td$model$tick == t, ]
  cat(sprintf("  %-8d %8.2f %8.2f\n", t, r$defect, r$tft))
}

all6 <- abm_run(pdn_setup(rep(c("random", "cooperate", "defect", "tit-for-tat",
                                "unforgiving", "unknown"), each = 4)),
                go, ticks = 400, seed = 5, record = "final")
cat("\nall six strategies together, tick 400\n")
for (s in c("unforgiving", "tit-for-tat", "defect", "unknown", "random",
            "cooperate")) {
  cat(sprintf("  %-14s %6.2f\n", s, avg(all6$agents, s, 400)))
}
cat("\nOne honest difference from NetLogo: there, agents wander a 441-patch world\n")
cat("and meet sparsely, so opponents recur rarely. Here everyone is paired\n")
cat("every tick out of 24, so each pair meets roughly every 23 ticks and the\n")
cat("retaliatory strategies get enough encounters to learn. The two\n")
cat("implementations are answering slightly different questions.\n")

# --- figure ---------------------------------------------------------------
# The crossover: TFT starts behind a defector and overtakes as it learns each
# individual one.
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

m_td <- td$model[td$model$tick > 0, ]
d <- rbind(
  data.frame(strategy = "defect",      tick = m_td$tick, payoff = m_td$defect),
  data.frame(strategy = "tit-for-tat", tick = m_td$tick, payoff = m_td$tft))

p <- ggplot(d, aes(tick, payoff, colour = strategy)) +
  geom_line(linewidth = 0.7) +
  theme_minimal() +
  labs(title = "PD N-person: tit-for-tat starts behind and overtakes",
       subtitle = "cumulative average payoff, 12 TFT against 12 defectors",
       x = "tick", y = "average payoff", colour = NULL)
print(p)
ggsave(fig_file("ns-26-pd-n-person-iterated.png"), p, width = 6, height = 4,
       dpi = 120)
