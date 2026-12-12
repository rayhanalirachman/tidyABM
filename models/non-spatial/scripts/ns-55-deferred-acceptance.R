# 55. Deferred acceptance / the stable marriage problem
#     (Gale & Shapley 1962, American Mathematical Monthly 69: 9-15)
library(tidyABM)

pref_edges <- function(n) {
  m_ids <- seq_len(n)
  w_ids <- (n + 1L):(2L * n)
  m_rank <- unlist(lapply(m_ids, function(i) sample.int(n)))
  w_rank <- unlist(lapply(w_ids, function(i) sample.int(n)))
  data.frame(
    from = c(rep(m_ids, each = n), rep(w_ids, each = n)),
    to   = c(rep(w_ids, times = n), rep(m_ids, times = n)),
    r    = as.numeric(c(m_rank, w_rank))
  )
}

da_world <- function(n = 100L) abm_setup(
  agents = list(
    men   = abm_agents(n = n, worst = 0, fiancee = NA_integer_,
                       win = FALSE, my_rank = NA_real_, her_rank = NA_real_),
    women = abm_agents(n = n, holder = NA_integer_, best = Inf)
  ),
  relations = list(pref = abm_relation(pref_edges(n), r = NA_real_))
)

go <- abm_go(abm_repeat(
  # every woman starts the round holding nobody and listening
  abm_rules(best ~ Inf, holder ~ NA_integer_),
  # every man proposes to the best woman who has not yet rejected him --
  # including, for an engaged man, his fiancee, who is exactly that woman
  abm_match(pair = "nearest",
            cost = if_else(pref_r <= own_worst, NA_real_, pref_r),
            eligible = .group == "men", among = .group == "women",
    # she hears every proposal at once and keeps the best
    abm_rules(my_rank ~ pref_r, her_rank ~ pref_r_back),
    abm_tell(best ~ her_rank, to = .partner,
             when = .group == "men" & !is.na(.partner), .resolve = "min"),
    abm_rules(win ~ !is.na(.partner) & her_rank == partner_best),
    abm_rules(fiancee ~ if_else(win, .partner, NA_integer_),
              worst   ~ if_else(!is.na(.partner) & !win, my_rank, worst)),
    abm_tell(holder ~ .id, to = .partner, when = win)),
  until = sum(.group == "men" & is.na(fiancee)) == 0,
  max = 5000
))

if (sys.nframe() == 0L) {
  cat("uniform random preferences, men proposing, 5 seeds each\n")
  cat("Pittel (1989): the proposing side averages ~ln n, the other ~n/ln n\n\n")
  cat(sprintf("%5s %8s %8s %10s %10s\n", "n", "men", "ln n", "women", "n/ln n"))
  ns <- c(25L, 50L, 100L, 200L)
  res <- abm_run(da_world, go, ticks = 1, seed = 1,
                 params   = list(n = ns), reps = 5,
                 measures = list(men   = ~mean(my_rank[.group == "men"]),
                                 women = ~mean(her_rank[.group == "men"])),
                 record   = "globals")$model
  fin <- res[res$tick == 1, ]
  sweep <- do.call(rbind, lapply(ns, function(n) {
    sub <- fin[fin$n == n, ]
    mr <- mean(sub$men); wr <- mean(sub$women)
    ln_n <- log(n); n_over_ln <- n / log(n)
    cat(sprintf("%5d %8.2f %8.2f %10.1f %10.1f\n", n, mr, ln_n, wr, n_over_ln))
    data.frame(n = n, men = mr, ln_n = ln_n, women = wr, n_over_ln = n_over_ln)
  }))

  # --- figure -------------------------------------------------------------
  # Parameter sweep on log axes: each side's mean rank of its partner against
  # Pittel's asymptotics. Proposing is worth a lot.
  library(ggplot2)

  .file <- grep("^--file=", commandArgs(), value = TRUE)
  source(file.path(dirname(sub("^--file=", "", c(.file, "x")[1])), "../../fig_file.R"))

  d <- rbind(
    data.frame(n = sweep$n, series = "men (proposing)",   rank = sweep$men),
    data.frame(n = sweep$n, series = "ln n",              rank = sweep$ln_n),
    data.frame(n = sweep$n, series = "women (receiving)", rank = sweep$women),
    data.frame(n = sweep$n, series = "n / ln n",          rank = sweep$n_over_ln))

  fig <- ggplot(d, aes(n, rank, colour = series)) +
    geom_line(linewidth = 0.7) + geom_point() +
    scale_x_log10() + scale_y_log10() +
    theme_minimal() +
    labs(title = "Deferred acceptance: the proposing side wins, by a lot",
         subtitle = "uniform random preferences, 5 seeds per size",
         x = "market size n", y = "mean rank of one's partner", colour = NULL)
  print(fig)
  ggsave(fig_file("ns-55-deferred-acceptance.png"), fig, width = 6, height = 4,
         dpi = 120)
}
