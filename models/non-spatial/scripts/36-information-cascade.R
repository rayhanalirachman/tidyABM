library(tidyABM)
library(dplyr)

# 36. Information cascade (Bikhchandani, Hirshleifer & Welch 1992) ----------
# Agents decide one at a time. Each sees a private signal that is right with
# probability p, and the *decisions*, not the signals, of everyone before it.
# Once the public tally leads by two, the signal stops mattering and everybody
# after copies, right or wrong.

setup <- abm_setup(
  agents  = abm_agents(n = 50, signal = "B", decision = NA_character_),
  globals = list(p = 0.7, nA = 0, nB = 0)
)

go <- abm_go(
  # the truth is A: everyone starts on "B", and with probability p is told "A"
  abm_rules(signal ~ "A", when = runif(n()) < p),
  abm_sequential(
    decision ~ case_when(nA - nB >= 2  ~ "A",
                         nA - nB <= -2 ~ "B",
                         TRUE          ~ signal),
    nA ~ nA + (decision == "A"),
    nB ~ nB + (decision == "B")
  )
)

result <- abm_run(setup, go, ticks = 1, seed = 1, reps = 400,
                  params   = list(p = c(0.55, 0.6, 0.7, 0.8, 0.9)),
                  measures = list(share_A = ~mean(decision == "A")),
                  record   = "globals")

sweep <- abm_measures(result) |>
  filter(tick == 1) |>
  summarise(observed = mean(share_A > 0.5), .by = p) |>
  mutate(bhw = p^2 / (p^2 + (1 - p)^2))
cat(sprintf("p = %.2f   correct cascades %.3f   BHW p^2/(p^2+(1-p)^2) = %.3f\n",
            sweep$p, sweep$observed, sweep$bhw), sep = "")

# --- figure ---------------------------------------------------------------
# Parameter sweep: the share of runs that cascade on the right answer, against
# Bikhchandani, Hirshleifer and Welch's closed form.
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

d <- rbind(
  data.frame(p = sweep$p, what = "observed",        value = sweep$observed),
  data.frame(p = sweep$p, what = "BHW closed form", value = sweep$bhw))

fig <- ggplot(d, aes(p, value, colour = what)) +
  geom_line(linewidth = 0.7) + geom_point() +
  ylim(0, 1) +
  theme_minimal() +
  labs(title = "Information cascade: right answers are not guaranteed",
       subtitle = "50 agents deciding in sequence, 400 replicates per point",
       x = "signal accuracy p", y = "share of runs cascading on A",
       colour = NULL)
print(fig)
ggsave(fig_file("36-information-cascade.png"), fig, width = 6, height = 4,
       dpi = 120)
