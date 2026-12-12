# 11. Daisyworld  (Daisyworld, NetLogo Models Library, after Watson & Lovelock 1983)
#
# Patches only, and it needs nothing past the lattice constructor -- which is
# the useful proof that "patch-only" is not "simple". A two-way global/lattice
# feedback loop, age structure and neighbour-seeded reproduction all fall out
# of steps that already exist: seeding an empty patch from a random daisy
# neighbour is `abm_match(pair = "network")`.
#
# Note the two `abm_rules()` calls for albedo and local_t. Every rule in one
# call sees the state at the START of the step, so a rule cannot read a column
# another rule in the same call just wrote.
#
# Reported: the Gaia result -- equilibrium temperature stays far flatter than
# the bare physics would give, held there by the shifting black/white mix.

library(tidyABM)

daisyworld <- abm_setup(
  agents = abm_agents(
    kind = ~sample(c("white", "black", "none"), n, TRUE, c(0.2, 0.2, 0.6)),
    age  = 0L, temperature = NA_real_),
  space = abm_space(type = "grid", dims = c(40, 40),
                    diagonals = TRUE, torus = TRUE),
  globals = list(luminosity = 1.0), seed = 1)

go <- abm_go(
  abm_rules(albedo ~ case_when(kind == "white" ~ 0.75,
                               kind == "black" ~ 0.25,
                               TRUE            ~ 0.40)),
  abm_rules(local_t ~ luminosity * (1 - albedo) * 40 - 5),
  abm_neighbours(t_in ~ mean(local_t)),
  abm_rules(temperature ~ 0.5 * local_t + 0.5 * t_in),

  abm_rules(age  ~ if_else(kind != "none", age + 1L, 0L),
            kind ~ if_else(age > 25L, "none", kind)),

  abm_match(
    pair = "network", eligible = kind == "none",
    abm_rules(kind ~ if_else(
      !is.na(partner_kind) & partner_kind != "none" &
        runif(n()) < pmax(0, 1 - ((temperature - 22.5) / 17.5)^2),
      partner_kind, kind))))

cat("40x40 torus, 300 ticks, luminosity swept\n\n")
res <- abm_run(daisyworld, go, ticks = 300,
               params = list(luminosity = seq(0.7, 1.4, by = 0.1)),
               seed = 1, record = "globals", progress = FALSE,
               measures = list(global_temp = ~mean(temperature),
                               white_f     = ~mean(kind == "white"),
                               black_f     = ~mean(kind == "black"),
                               bare_t      = ~mean(luminosity * (1 - 0.40) * 40 - 5)))
lums <- seq(0.7, 1.4, by = 0.1)
fin <- res$model[res$model$tick == 300, ]
tab <- data.frame(
  luminosity = fin$luminosity,
  temp       = round(fin$global_temp, 2),
  bare_rock  = round(fin$bare_t, 2),
  white      = round(fin$white_f, 2),
  black      = round(fin$black_f, 2))
print(tab, row.names = FALSE)
cat("\n  `bare_rock` is what the temperature would be with no daisies at all.\n")
cat("  Across the middle of the range the daisy mix shifts from black-heavy\n")
cat("  to white-heavy and holds `temp` far flatter than `bare_rock` moves.\n")

# --- figure ---------------------------------------------------------------
# Parameter sweep: planetary temperature against luminosity, with and without
# the daisies. The flat stretch is the Gaia result.
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

# Okabe-Ito, colour-blind safe; the same series colours in every script
pal <- c("#0072B2", "#E69F00", "#009E73")
fig_theme <- theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom",
        plot.title.position = "plot")

d <- rbind(
  data.frame(luminosity = tab$luminosity, world = "with daisies",
             temp = tab$temp),
  data.frame(luminosity = tab$luminosity, world = "bare rock",
             temp = tab$bare_rock))
d$world <- factor(d$world, levels = c("with daisies", "bare rock"))

p <- ggplot(d, aes(luminosity, temp, colour = world)) +
  geom_line(linewidth = 0.7) + geom_point(size = 2) +
  scale_colour_manual(values = pal) +
  fig_theme +
  labs(title = "Daisyworld: the daisies hold the temperature flat",
       subtitle = "40x40 torus, 300 ticks per luminosity",
       x = "luminosity", y = "mean temperature", colour = NULL)
print(p)
ggsave(fig_file("sp-11-daisyworld.png"), p, width = 7, height = 4.5, dpi = 150,
       bg = "white")
