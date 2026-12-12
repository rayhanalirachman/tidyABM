library(tidyABM)

# 31. Simple Birth Rates (Wilensky 1997, NetLogo Biology) -------------------
# Two populations differing only in fertility, sharing one carrying capacity.
# A fertility of 3.4 means "three children, and a 40% chance of a fourth".

pop <- abm_setup(
  agents = abm_agents(
    n      = K,
    colour = ~rep(c("red", "blue"), length.out = n),
    fert   = ~if_else(rep(c("red", "blue"), length.out = n) == "red",
                      red_fertility, blue_fertility),
    parent = FALSE
  ),
  globals = list(red_fertility = 3.4, blue_fertility = 3.0, K = 300),
  seed = 1
)

go <- abm_go(
  abm_rules(parent ~ TRUE, born ~ 0),
  # one clone per whole unit of fertility, plus one more with the leftover
  # probability. `parent` keeps the newborns out of the later birth steps, so
  # nobody becomes a grandparent within a single generation.
  rep(list(abm_birth(when    = parent & runif(n()) < pmin(fert - born, 1),
                     cost    = born ~ born + 1,
                     inherit = list(parent ~ FALSE, born ~ 0))),
      4L),
  abm_death(when = rank(runif(n()), ties.method = "random") > K))

result <- abm_run(pop, go, ticks = 60, seed = 1,
                  params   = list(red_fertility = c(3.4, 3.0)),
                  measures = list(reds = ~sum(colour == "red")),
                  record   = "globals")

m1 <- result$model[result$model$red_fertility == 3.4, ]
m2 <- result$model[result$model$red_fertility == 3.0, ]
tr  <- setNames(m1$reds, m1$tick)
tr2 <- setNames(m2$reds, m2$tick)

cat("reds (fert 3.4) vs blues (fert 3.0), out of 300:\n")
print(tr[c(1, 6, 11, 21, 41, 61)])
cat("blue extinct at generation:",
    if (any(tr == 300)) names(tr)[which(tr == 300)[1]] else "not within 60", "\n")

# equal fertility: drift, not selection
cat("equal fertility, reds after 60 generations:", tr2[["60"]], "\n")

# --- figure ---------------------------------------------------------------
# Time series: the red share under a fertility edge, against equal fertility,
# which is drift rather than selection.
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

curve_of <- function(tr, lab) data.frame(
  case = lab, generation = as.integer(names(tr)), reds = as.numeric(tr) / 300)

d <- rbind(curve_of(tr,  "3.4 vs 3.0"),
           curve_of(tr2, "3.0 vs 3.0"))

fig <- ggplot(d, aes(generation, reds, colour = case)) +
  geom_line(linewidth = 0.7) +
  ylim(0, 1) +
  theme_minimal() +
  labs(title = "Simple birth rates: a 13% fertility edge is decisive",
       subtitle = "300 slots, shared carrying capacity, 60 generations",
       x = "generation", y = "share red", colour = "fertility")
print(fig)
ggsave(fig_file("ns-31-simple-birth-rates.png"), fig, width = 6, height = 4,
       dpi = 120)
