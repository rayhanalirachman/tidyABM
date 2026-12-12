# 15. Ethnocentrism  (Hammond & Axelrod 2006, J. Confl. Resolut. 50: 926-936)
#
# Two strategy bits -- cooperate with your own tag, cooperate with others -- and
# local reproduction, which is what makes "same tag" start predicting "will
# cooperate with me". The well-mixed condition is the paper's own control, and
# egoists win it.
#
# Reported: the four strategy shares at tick 400, means over five population
# draws, in both conditions.
library(tidyABM)

pop <- abm_setup(
  agents  = abm_agents(n = 400,
                       tag      = ~sample(c("red", "blue"), n, replace = TRUE),
                       coop_in  = ~sample(c(TRUE, FALSE), n, replace = TRUE),
                       coop_out = ~sample(c(TRUE, FALSE), n, replace = TRUE),
                       ptr      = ~base_ptr),
  network = abm_network(type = "regular", degree = 4),
  globals = list(cost = 0.01, benefit = 0.03, base_ptr = 0.12,
                 death_rate = 0.10, capacity = 800))

ethno_steps <- function(attach) list(
  abm_match(pair = "network",
    abm_rules(give ~ if_else(partner_tag == tag, coop_in, coop_out)),
    abm_rules(ptr ~ base_ptr - cost * give + benefit * partner_give)),
  # the only difference between the two conditions: where a newborn is put
  abm_birth(when = runif(n()) < ptr, links = 4, attach = attach),
  abm_death(when = runif(n()) <
              death_rate + 0.25 * pmax(0, (n() - capacity) / capacity)),
  # immigrants with random traits
  abm_birth(n = 8, links = 4, attach = "neighbour", inherit = list(
    tag      ~ sample(c("red", "blue"), n(), replace = TRUE),
    coop_in  ~ sample(c(TRUE, FALSE),   n(), replace = TRUE),
    coop_out ~ sample(c(TRUE, FALSE),   n(), replace = TRUE)))
)

go_mixed <- abm_go(ethno_steps("neighbour"))
go_local <- abm_go(ethno_steps("parent"))

label <- function(ci, co) ifelse(ci & co, "altruist",
                          ifelse(ci & !co, "ethnocentric",
                          ifelse(!ci & co, "traitor", "egoist")))

res_mixed <- abm_run(pop, go_mixed, ticks = 400, seed = 1, reps = 5, record = "final")
res_local <- abm_run(pop, go_local, ticks = 400, seed = 1, reps = 5, record = "final")

kinds <- c("ethnocentric", "altruist", "egoist", "traitor")
shares_of <- function(df) {
  s <- vapply(split(df, df$.rep), function(d) {
    k <- label(d$coop_in, d$coop_out)
    vapply(kinds, function(x) mean(k == x), numeric(1))
  }, numeric(4))
  rowMeans(s)
}

cat("400 agents, 4-regular network, 400 ticks, five population draws\n\n")
tab <- rbind(
  data.frame(condition = "well mixed", t(shares_of(res_mixed$agents))),
  data.frame(condition = "local",      t(shares_of(res_local$agents))))
cat(sprintf("%-12s %14s %10s %8s %9s\n", "", kinds[1], kinds[2], kinds[3],
            kinds[4]))
for (i in 1:2) {
  cat(sprintf("%-12s %14.3f %10.3f %8.3f %9.3f\n", tab$condition[i],
              tab$ethnocentric[i], tab$altruist[i], tab$egoist[i],
              tab$traitor[i]))
}
cat(sprintf("\nlocal reproduction takes egoism from %.2f to %.2f\n",
            tab$egoist[1], tab$egoist[2]))

# the network the run is actually on, which is what `links = 4` is for
r <- abm_run(pop, go_local, ticks = 400, seed = 1, record = "final")
e <- abm_edges(r)
last <- r$agents[r$agents$tick == 400, ]
deg <- table(factor(c(e$from, e$to), levels = last$.id))
tag <- setNames(last$tag, last$.id)
cat(sprintf("mean degree at tick 400: %.2f, isolated %.0f%%, same-tag edges %.0f%%\n",
            mean(deg), 100 * mean(deg == 0),
            100 * mean(tag[as.character(e$from)] == tag[as.character(e$to)],
                       na.rm = TRUE)))

# --- figure ---------------------------------------------------------------
# Final-state comparison: the four strategy shares in each condition.
library(ggplot2)

.file <- grep("^--file=", commandArgs(), value = TRUE)
source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

d <- data.frame(
  condition = factor(rep(tab$condition, each = 4),
                     levels = c("well mixed", "local")),
  strategy  = factor(rep(kinds, 2), levels = kinds),
  share     = c(unlist(tab[1, kinds]), unlist(tab[2, kinds])))

p <- ggplot(d, aes(strategy, share, fill = condition)) +
  geom_col(position = "dodge") +
  theme_minimal() +
  labs(title = "Ethnocentrism: local reproduction is what kills egoism",
       subtitle = "share of the population at tick 400, mean of five draws",
       x = NULL, y = "share of population", fill = NULL)
print(p)
ggsave(fig_file("ns-15-ethnocentrism-hammond-axelrod.png"), p,
       width = 6, height = 4, dpi = 120)
