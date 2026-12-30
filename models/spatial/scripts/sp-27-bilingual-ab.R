# 27. Bilinguals and Language Competition: the AB Model  (Castello, Eguiluz &
#     San Miguel 2006, New Journal of Physics 8: 308)
#
# Speakers of A, of B and of both (AB) on a square lattice. Nobody goes straight
# from A to B: an A speaker becomes bilingual with probability half the share of
# B-only neighbours, and a bilingual drops A with probability half the share of
# neighbours who speak B at all. Everybody then lives in smooth domains whose
# borders shorten, where the plain voter model only roughens them.
#
# Reported: the share of neighbouring pairs that differ, over time, with and
# without bilinguals, and the exponent of its decay.

library(tidyABM)

world <- abm_setup(
  agents = abm_agents(lang = ~sample(c("A", "B"), n, replace = TRUE),
                      a = 0, b = 0, border = 0),
  space  = abm_space(type = "grid", dims = c(150, 150), diagonals = FALSE)
)

go <- abm_go(
  abm_neighbours(a ~ mean(lang == "A"), b ~ mean(lang == "B")),
  abm_rules(lang ~ case_when(
    lang == "A"  & runif(n()) < b / 2 ~ "AB",
    lang == "B"  & runif(n()) < a / 2 ~ "AB",
    lang == "AB" ~ {
      u <- runif(n())
      if_else(u < (1 - a) / 2, "B", if_else(u > 1 - (1 - b) / 2, "A", "AB"))
    },
    .default = lang
  )),
  abm_neighbours(border ~ mean(lang != own_lang))
)

go_voter <- abm_go(
  abm_neighbours(b ~ mean(lang == "B")),
  abm_rules(lang ~ if_else(runif(n()) < b, "B", "A"), when = runif(n()) < 0.5),
  abm_neighbours(border ~ mean(lang != own_lang))
)

run <- function(steps, model) {
  r <- abm_run(world, steps, ticks = 1000, reps = 5, seed = 1, record = "globals",
               measures = list(border = ~mean(border), bilingual = ~mean(lang == "AB")),
               progress = FALSE)$model
  cbind(aggregate(cbind(border, bilingual) ~ tick, data = r, FUN = mean), model = model)
}
d <- rbind(run(go, "AB model"), run(go_voter, "voter model"))

slope <- function(m) {
  k <- d[d$model == m & d$tick >= 30 & d$tick <= 1000, ]
  -coef(lm(log(border) ~ log(tick), data = k))[[2]]
}
tab <- reshape(d[d$tick %in% c(10, 30, 100, 300, 1000), c("tick", "border", "model")],
               idvar = "tick", timevar = "model", direction = "wide")
names(tab) <- c("tick", "ab_model", "voter_model")
tab[2:3] <- round(tab[2:3], 4)
cat("150x150 torus, four neighbours, 5 seeds; share of neighbouring pairs that differ\n\n")
print(tab, row.names = FALSE)
cat(sprintf("\n  decay exponent, ticks 30-1000: AB model %.2f, voter model %.2f\n",
            slope("AB model"), slope("voter model")))
cat(sprintf("  bilinguals at tick 100: %.3f\n",
            d$bilingual[d$model == "AB model" & d$tick == 100]))

# --- figure ---------------------------------------------------------------
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))
p <- ggplot(d[d$tick > 0, ], aes(tick, border, colour = model)) +
  geom_line(linewidth = 0.7) +
  scale_x_log10() + scale_y_log10() +
  scale_colour_manual(values = c("#0072B2", "#D55E00", "#009E73", "#CC79A7")) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot",
        legend.position = "bottom") +
  labs(title = "AB model: bilinguals make the borders between languages shorten",
       subtitle = "150x150 torus, mean of 5 seeds",
       x = "tick (log10)", y = "neighbouring pairs that differ (log10)", colour = NULL)
print(p)
ggsave(fig_file("sp-27-bilingual-ab.png"), p, width = 7, height = 4.5, dpi = 150, bg = "white")
