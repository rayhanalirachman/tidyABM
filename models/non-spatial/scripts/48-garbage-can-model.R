# 48. A garbage can model of organizational choice
#     (Cohen, March & Olsen 1972, Admin. Sci. Q. 17: 1-25)
library(tidyABM)

gc_world <- abm_setup(
  agents = list(
    choices = abm_agents(
      n = 10, entry = ~seq_len(n), energy = 0, added = 0,
      kind = ~rep(1:3, length.out = n),
      n_att = 0L, ever = 0L, deficit = ~need, made = FALSE, fresh = FALSE,
      members = ~vector("list", n), style = NA_character_, made_at = NA_integer_),
    problems = abm_agents(
      n = 20, entry = ~rep(1:10, length.out = n),
      kind = ~sample(1:3, n, replace = TRUE),
      solved = FALSE, att = NA_integer_),
    dms = abm_agents(n = 10, power = 0.55,
                     kind = ~rep(1:3, length.out = n))
  ),
  globals = list(open = TRUE, need = 1.1 * 10 * 0.55 * 20 / 20, base = 1L)
)

go <- abm_go(
  abm_rules(n_att ~ 0L, added ~ 0, fresh ~ FALSE,
            members ~ vector("list", n())),

  # every live problem attaches to the accessible choice that is closest to
  # being made -- the cost is an energy deficit, not a distance
  abm_match(
    pair = "nearest",
    cost = if_else(open | kind == own_kind, deficit, NA_real_),
    eligible = .group == "problems" & !solved & entry <= .tick,
    among    = .group == "choices"  & !made   & entry <= .tick,
    abm_rules(att ~ .partner),
    abm_tell(n_att ~ 1L, to = .partner,
             when = .group == "problems" & !solved & entry <= .tick & !is.na(.partner),
             .resolve = "sum"),
    # ...and tells the choice who it is, so the choice can answer back later
    abm_tell(members ~ .id, to = .partner,
             when = .group == "problems" & !solved & entry <= .tick & !is.na(.partner),
             .resolve = "collect")),

  # every decision maker puts its energy where it will make most difference
  abm_match(
    pair = "nearest",
    cost = if_else(open | kind == own_kind, deficit, NA_real_),
    eligible = .group == "dms",
    among    = .group == "choices" & !made & entry <= .tick,
    abm_tell(added ~ power, to = .partner,
             when = .group == "dms" & !is.na(.partner), .resolve = "sum")),
  abm_rules(energy ~ energy + added, ever ~ ever + n_att),

  abm_rules(fresh ~ !made & energy >= need * (base + n_att)),
  abm_rules(
    made ~ made | fresh,
    made_at ~ if_else(fresh, .tick, made_at),
    style ~ dplyr::case_when(
      !fresh      ~ style,
      n_att > 0L  ~ "resolution",
      ever > 0L   ~ "flight",
      TRUE        ~ "oversight")),
  # a choice that has just been made solves everything still attached to it
  abm_tell(solved ~ TRUE, to = lapply(members, function(v) unlist(v)),
           when = .group == "choices" & fresh),
  abm_rules(deficit ~ pmax(0, need * (base + n_att) - energy))
)

res <- abm_run(gc_world, go, ticks = 20, seed = 1,
               params = list(open = c(TRUE, FALSE),
                             need = c(0.5, 1.1, 2.2, 3.3) * 10 * 0.55 * 20 / 20),
               reps   = 20,
               record = "final")$agents

cat(sprintf("%-12s %6s %8s %11s %8s %10s %10s\n", "access", "load", "decided",
            "resolution", "flight", "oversight", "solved"))
sweep <- list()
for (acc in c("unsegmented", "specialized"))
for (load in c(0.5, 1.1, 2.2, 3.3)) {
  nd <- load * 10 * 0.55 * 20 / 20
  sub <- res[res$open == (acc == "unsegmented") & abs(res$need - nd) < 1e-9, ]
  out <- t(vapply(split(sub, sub$.rep), function(f) {
    ch <- f[f$.group == "choices", ]; pr <- f[f$.group == "problems", ]
    c(made = sum(ch$made), res = sum(ch$style == "resolution", na.rm = TRUE),
      fli = sum(ch$style == "flight", na.rm = TRUE),
      ove = sum(ch$style == "oversight", na.rm = TRUE),
      sol = sum(pr$solved))
  }, numeric(5)))
  o <- colMeans(out)
  cat(sprintf("%-12s %6.1f %8.1f %11.1f %8.1f %10.1f %10.1f\n", acc, load,
              o[["made"]], o[["res"]], o[["fli"]], o[["ove"]], o[["sol"]]))
  sweep[[length(sweep) + 1]] <- data.frame(
    access = acc, load = load,
    style = factor(c("resolution", "flight", "oversight"),
                   levels = c("resolution", "flight", "oversight")),
    n = c(o[["res"]], o[["fli"]], o[["ove"]]))
}
sweep <- do.call(rbind, sweep)

# --- figure ---------------------------------------------------------------
# Parameter sweep: how the ten choices get made, by load and access structure.
# Cohen, March and Olsen's headline is that resolution is the minority route.
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

fig <- ggplot(sweep, aes(factor(load), n, fill = style)) +
  geom_col() +
  facet_wrap(~access) +
  theme_minimal() +
  labs(title = "Garbage can: most choices are not made by resolving anything",
       subtitle = "10 choices, 20 problems, 20 periods, 20 seeds",
       x = "problem load", y = "choices made", fill = NULL)
print(fig)
ggsave(fig_file("48-garbage-can-model.png"), fig, width = 6, height = 4,
       dpi = 120)
